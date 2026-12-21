module Backend.Virtual (virtualify) where

import Backend.Asm (Block (..), BlockId (..), Callee (..), FunDef (..), Inst (..), Operand (..), Program (..), RegClass (..), SingClass (..), SomeClass (..), Stmt (..), Terminator (..), expect)
import Basic (Binder (..), Lit (..), Rel (..))
import Basic qualified as B
import Data.Bool (bool)
import Data.Foldable (for_, traverse_)
import Data.Functor ((<&>))
import Data.Int (Int32)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe, maybeToList)
import Data.Type.Equality ((:~:) (Refl))
import Data.Word (Word32)
import Effectful (Eff, (:>))
import Effectful.Reader.Static (Reader, asks, local, runReader)
import Effectful.State.Static.Local (State, get, modify, put, runState)
import Effectful.Writer.Static.Local (Writer, execWriter, tell)
import Imm (SImm (..), simm, slit, uimm, ulit)
import Middleend.Closure (Captured (..), Closure (..), freeVars)
import Middleend.Closure qualified as C
import Middleend.KNormal (FunBind (..))
import Name (Fresh, Id, Label (..), Symbol, fresh)
import Type qualified as T

wordOffset :: Int -> SImm 12
wordOffset i = fromMaybe (error $ "unsupported(wordOffset): too many fields " <> show i) (simm (4 * i))

freshBlock :: (Fresh :> es) => Symbol -> Eff es BlockId
freshBlock = fmap BlockId . fresh

classOf :: T.Type -> SomeClass
classOf (T.Type ty) = case ty of
  T.Unit -> SomeClass SVoid
  T.Float -> SomeClass SFPR
  _ -> SomeClass SGPR

type Env = M.Map Id SomeClass

type Statics = M.Map Id (SImm 12)

type Body = [Stmt Id Id]

type Blocks r = M.Map BlockId (Block r Id Id)

data Cont es (c :: RegClass) (r :: RegClass) where
  Return :: Cont es r r
  Join :: BlockId -> Cont es c r
  Bind :: Maybe (Operand c Id Id) -> Eff es (Terminator r Id Id) -> Cont es c r

emit :: (State Body :> es) => Stmt Id Id -> Eff es ()
emit s = modify (s :)

block :: (State Body :> es, Writer (Blocks r) :> es) => BlockId -> [Id] -> [Id] -> Eff es (Terminator r Id Id) -> Eff es ()
block label xparams fparams m = do
  outer <- get @Body
  put @Body []
  term <- m
  body <- get
  put outer
  tell $ M.singleton label (Block xparams fparams (reverse body) term)

operand :: SingClass c -> Id -> Maybe (Operand c Id Id)
operand c ident = case c of
  SGPR -> Just (Gpr ident)
  SFPR -> Just (Fpr ident)
  SVoid -> Nothing

classOfVar :: (Reader Env :> es) => Id -> Eff es SomeClass
classOfVar x = asks (fromMaybe (error $ "unreachable(classOfVar): cannot find " <> show x) . M.lookup x)

partitionByClass :: [(Id, SomeClass)] -> ([Id], [Id])
partitionByClass = foldr step ([], [])
  where
    step (n, SomeClass SGPR) (xs, fs) = (n : xs, fs)
    step (n, SomeClass SFPR) (xs, fs) = (xs, n : fs)
    step (_, SomeClass SVoid) (xs, fs) = (xs, fs)

deliver :: (State Body :> es) => Cont es c r -> Operand c Id Id -> Eff es (Terminator r Id Id)
deliver k op = case k of
  Return -> pure (Ret op)
  Join j -> pure $ case op of
    Gpr x -> Jump j [x] []
    Fpr f -> Jump j [] [f]
  Bind dst m -> emit (Let dst (Mv op)) *> m

deliverUnit :: Cont es Void r -> Eff es (Terminator r Id Id)
deliverUnit = \case
  Return -> pure RetUnit
  Join j -> pure (Jump j [] [])
  Bind _ m -> m

yield :: (Fresh :> es, State Body :> es) => SingClass c -> Cont es c r -> Inst c Id Id -> Eff es (Terminator r Id Id)
yield c k inst = case (k, c) of
  (Bind dst m, _) -> emit (Let dst inst) *> m
  (_, SVoid) -> emit (Let Nothing inst) *> deliverUnit k
  (_, SGPR) -> do t <- fresh "t"; let op = Gpr t in emit (Let (Just op) inst) *> deliver k op
  (_, SFPR) -> do t <- fresh "t"; let op = Fpr t in emit (Let (Just op) inst) *> deliver k op

fill :: (Fresh :> es, Reader Env :> es, State Body :> es) => Id -> Id -> Id -> Eff es ()
fill arr size initial = do
  bits <- fresh "bits"
  classOfVar initial >>= \case
    SomeClass SVoid -> pure ()
    SomeClass SGPR -> call initial
    SomeClass SFPR -> emit (Let (Just (Gpr bits)) (BitsOfFloat initial)) *> call bits
  where
    call val = emit $ Let Nothing (Call (Direct (Global "hamal_fill")) [arr, size, val] [])

loadField :: (State Body :> es) => Id -> (Binder Id T.Type, SImm 12) -> Eff es ()
loadField base (Binder {name, ty}, offset) = case classOf ty of
  SomeClass SGPR -> emit $ Let (Just (Gpr name)) (Lw offset base)
  SomeClass SFPR -> emit $ Let (Just (Fpr name)) (FLw offset base)
  SomeClass SVoid -> pure ()

storeField :: (State Body :> es) => Id -> (Id, SomeClass, SImm 12) -> Eff es ()
storeField base (name, c, offset) = case c of
  SomeClass SGPR -> emit $ Let Nothing (Store (Gpr name) offset base)
  SomeClass SFPR -> emit $ Let Nothing (Store (Fpr name) offset base)
  SomeClass SVoid -> pure ()

vExp :: (Fresh :> es, Reader Env :> es, Reader Statics :> es, Writer (Blocks r) :> es, State Body :> es) => SingClass c -> Cont es c r -> C.Exp -> Eff es (Terminator r Id Id)
vExp c k = \case
  C.Lit lit -> case lit of
    Unit | Refl <- expect c SVoid -> deliverUnit k
    Bool b | Refl <- expect c SGPR -> yield c k (Li (bool 0 1 b))
    Int n | Refl <- expect c SGPR -> yield c k (Li n)
    Float f | Refl <- expect c SFPR -> yield c k (FLi f)
  C.Var name -> case c of
    SVoid -> deliverUnit k
    SGPR -> deliver k (Gpr name)
    SFPR -> deliver k (Fpr name)
  C.PrimOp op -> vPrimOp c k op
  C.AppDir label args -> do
    cargs <- traverse (\arg -> (arg,) <$> classOfVar arg) args
    let (xargs, fargs) = partitionByClass cargs
    yield c k (Call (Direct label) xargs fargs)
  C.AppCls closure args -> do
    cargs <- traverse (\arg -> (arg,) <$> classOfVar arg) args
    let (xargs, fargs) = partitionByClass cargs
    code <- fresh "code"
    emit $ Let (Just (Gpr code)) (Lw (slit 0) closure)
    yield c k (Call (Indirect code) (xargs <> [closure]) fargs)
  C.Jump join args -> do
    cargs <- traverse (\arg -> (arg,) <$> classOfVar arg) args
    let (xargs, fargs) = partitionByClass cargs
    pure (Jump (BlockId join) xargs fargs)
  C.If cnd thn els -> do
    tl <- freshBlock "then"
    el <- freshBlock "else"
    k' <- case k of
      (Return; Join {}) -> pure k
      Bind dst suf -> do
        j <- freshBlock "join"
        let (xparams, fparams) = case dst of
              Just (Gpr x) -> ([x], [])
              Just (Fpr f) -> ([], [f])
              Nothing -> ([], [])
        block j xparams fparams suf
        pure (Join j)
    block tl [] [] (vExp c k' thn)
    block el [] [] (vExp c k' els)
    zero <- fresh "zero"
    emit $ Let (Just (Gpr zero)) (Li 0)
    pure $ Br Neq (Gpr cnd) (Gpr zero) tl el
  C.Let binder rhs body | SomeClass c' <- classOf binder.ty -> do
    let body' = local (M.insert binder.name (SomeClass c')) (vExp c k body)
    vExp c' (Bind (operand c' binder.name) body') rhs
  C.LetTuple binders rhs body -> do
    traverse_ (loadField rhs) [field | field@(Binder {name}, _) <- zip binders (wordOffset <$> [0 ..]), name `elem` freeVars body]
    local (M.fromList [(b.name, classOf b.ty) | b <- binders] <>) (vExp c k body)
  C.LetCls binder Closure {entry, actualFv} body -> do
    code <- fresh "code"
    allocate binder.name (4 * fromIntegral (length actualFv) + 4)
    emit $ Let (operand SGPR code) (La entry)
    emit $ Let Nothing (Store (Gpr code) (slit 0) binder.name)
    traverse_ (storeField binder.name) (zipWith (\fv offset -> (fv.name, classOf fv.ty, offset)) actualFv (wordOffset <$> [1 ..]))
    local (M.insert binder.name (SomeClass SGPR)) (vExp c k body)
  C.LetJoin FunBind {name, params, rhs} body -> do
    k' <- joinable k
    let cparams = [(p.name, classOf p.ty) | p <- params]
        (xparams, fparams) = partitionByClass cparams
    block (BlockId name) xparams fparams (local (M.fromList cparams <>) (vExp c k' rhs))
    vExp c k' body

allocate :: (State Body :> es, Fresh :> es) => Id -> Int32 -> Eff es ()
allocate dst size = case uimm size of
  Just imm -> emit $ Let (Just (Gpr dst)) (Alloc imm)
  Nothing -> do
    bytes <- fresh "bytes"
    emit $ Let (Just (Gpr bytes)) (Li size)
    emit $ Let (Just (Gpr dst)) (AllocDyn bytes)

joinable :: (Fresh :> es, State Body :> es, Writer (Blocks r) :> es) => Cont es c r -> Eff es (Cont es c r)
joinable = \case
  Bind dst suf -> do
    join <- freshBlock "join"
    let (xparams, fparams) = case dst of
          Just (Gpr x) -> ([x], [])
          Just (Fpr f) -> ([], [f])
          Nothing -> ([], [])
    block join xparams fparams suf
    pure (Join join)
  k -> pure k

withDst :: (Fresh :> es, State Body :> es) => Symbol -> Cont es GPR r -> (Id -> Eff es ()) -> Eff es (Terminator r Id Id)
withDst hint k initialize = case k of
  Bind (Just (Gpr dst)) m -> initialize dst *> m
  _ -> do
    dst <- fresh hint
    initialize dst
    deliver k (Gpr dst)

vPrimOp :: forall c es r. (Fresh :> es, Reader Env :> es, Reader Statics :> es, State Body :> es) => SingClass c -> Cont es c r -> B.PrimOp Id -> Eff es (Terminator r Id Id)
vPrimOp c k = \case
  B.Not b | Refl <- expect c SGPR -> yield c k (Xori b (slit 1))
  B.Xor lhs rhs | Refl <- expect c SGPR -> yield c k (Xor lhs rhs)
  B.Neg b | Refl <- expect c SGPR -> yield c k (Neg b)
  B.Add lhs rhs | Refl <- expect c SGPR -> yield c k (Add lhs rhs)
  B.Sub lhs rhs | Refl <- expect c SGPR -> yield c k (Sub lhs rhs)
  B.Slli n shamt | Refl <- expect c SGPR -> yield c k (Slli n shamt)
  B.Srai n shamt | Refl <- expect c SGPR -> yield c k (Srai n shamt)
  B.FNeg f | Refl <- expect c SFPR -> yield c k (FNeg f)
  B.FAdd lhs rhs | Refl <- expect c SFPR -> yield c k (FAdd lhs rhs)
  B.FSub lhs rhs | Refl <- expect c SFPR -> yield c k (FSub lhs rhs)
  B.FMul lhs rhs | Refl <- expect c SFPR -> yield c k (FMul lhs rhs)
  B.FDiv lhs rhs | Refl <- expect c SFPR -> yield c k (FDiv lhs rhs)
  B.FSqrt f | Refl <- expect c SFPR -> yield c k (FSqrt f)
  B.FAbs f | Refl <- expect c SFPR -> yield c k (FAbs f)
  B.Floor f | Refl <- expect c SFPR -> yield c k (Floor f)
  B.Set cmp lhs rhs | Refl <- expect c SGPR -> case cmp of
    B.ICmp rel -> case rel of
      Eq -> via Seqz (Xor lhs rhs)
      Neq -> via Snez (Xor lhs rhs)
      Lt -> yield c k (Slt lhs rhs)
      Le -> via (`Xori` slit 1) (Slt rhs lhs)
      Gt -> yield c k (Slt rhs lhs)
      Ge -> via (`Xori` slit 1) (Slt lhs rhs)
    B.FCmp rel -> case rel of
      Eq -> yield c k (Feq lhs rhs)
      Neq -> via (`Xori` slit 1) (Feq lhs rhs)
      Lt -> yield c k (Flt lhs rhs)
      Le -> yield c k (Fle lhs rhs)
      Gt -> yield c k (Flt rhs lhs)
      Ge -> yield c k (Fle rhs lhs)
    where
      via cont inst = do
        t <- fresh "via"
        emit $ Let (Just (Gpr t)) inst
        yield c k (cont t)
  B.Tuple idents | Refl <- expect c SGPR -> withDst "tuple" k \tuple -> do
    asks @Statics (M.lookup tuple) >>= \case
      Just (SImm static) -> emit $ Let (Just (Gpr tuple)) (Li static)
      Nothing -> allocate tuple (4 * fromIntegral (length idents))
    classes <- traverse classOfVar idents
    traverse_ (storeField tuple) (zip3 idents classes (wordOffset <$> [0 ..]))
  B.Array size initial | Refl <- expect c SGPR -> withDst "arr" k \arr -> do
    asks @Statics (M.lookup arr) >>= \case
      Just (SImm addr) -> emit $ Let (Just (Gpr arr)) (Li addr)
      Nothing -> do
        bytes <- fresh "bytes"
        emit $ Let (Just (Gpr bytes)) (Slli size (ulit 2))
        emit $ Let (Just (Gpr arr)) (AllocDyn bytes)
    fill arr size initial
  B.Get arr idx -> do
    baseM <- asks @Statics (M.lookup arr)
    offset <- fresh "offset"
    addr <- fresh "addr"
    emit $ Let (Just (Gpr offset)) (Slli idx (ulit 2))
    emit $ Let (Just (Gpr addr)) (maybe (Add offset arr) (Addi offset) baseM)
    case c of
      SGPR -> yield c k (Lw (slit 0) addr)
      SFPR -> yield c k (FLw (slit 0) addr)
      SVoid -> deliverUnit k
  B.Put arr idx rhs | Refl <- expect c SVoid -> do
    baseM <- asks @Statics (M.lookup arr)
    offset <- fresh "offset"
    addr <- fresh "addr"
    SomeClass crhs <- classOfVar rhs
    case operand crhs rhs of
      Nothing -> deliverUnit k
      Just op -> do
        emit $ Let (Just (Gpr offset)) (Slli idx (ulit 2))
        emit $ Let (Just (Gpr addr)) (maybe (Add offset arr) (Addi offset) baseM)
        yield c k (Store op (slit 0) addr)
  B.FloatOfInt n | Refl <- expect c SFPR -> yield c k (FloatOfInt n)
  B.IntOfFloat f | Refl <- expect c SGPR -> yield c k (IntOfFloat f)
  B.In {} | Refl <- expect c SGPR -> do
    base <- fresh "base"
    emit $ Let (Just (Gpr base)) (Li mmioBase)
    yield c k (In base)
  B.Out x | Refl <- expect c SVoid -> do
    base <- fresh "base"
    emit $ Let (Just (Gpr base)) (Li mmioBase)
    yield c k (Out base x)
  B.Coerce x ->
    classOfVar x >>= \(SomeClass c') -> case (c', c) of
      (SGPR, SGPR) -> deliver k (Gpr x)
      (SFPR, SFPR) -> deliver k (Fpr x)
      (SGPR, SFPR) -> yield c k (FloatOfBits x)
      (SFPR, SGPR) -> yield c k (BitsOfFloat x)
      (_, SVoid) -> deliverUnit k
      (SVoid, _) -> error "coerce: unit has no bits"
  where
    mmioBase = fromIntegral (0xffff0000 :: Word32)

evalBody :: Eff (State Body : es) a -> Eff es a
evalBody m =
  runState [] m <&> \(a, s') -> case s' of
    [] -> a
    _ -> error $ "unreachable(evalBody): remain stmts" <> show s'

vFunc :: (Fresh :> es, Reader Statics :> es) => C.FunDef -> Eff es (FunDef Id Id)
vFunc C.FunDef {name, params, captured, ret, rhs} | SomeClass cret <- classOf ret = do
  statics <- M.toList <$> asks @Statics (`M.restrictKeys` freeVars rhs)
  let formalFv = maybe [] (.formalFv) captured
      selfL = maybeToList ((.self) <$> captured)
      env =
        M.fromList $
          [(self, SomeClass SGPR) | self <- selfL]
            <> [(b.name, classOf b.ty) | b <- params <> formalFv]
            <> [(static, SomeClass SGPR) | (static, _) <- statics]
      (xparams, fparams) = partitionByClass [(b.name, classOf b.ty) | b <- params]
  entry <- freshBlock "entry"
  blocks <-
    execWriter . runReader env . evalBody $
      block entry (xparams <> selfL) fparams do
        traverse_ (loadField name) (zip formalFv (wordOffset <$> [1 ..]))
        for_ statics \(static, SImm addr) ->
          emit $ Let (Just (Gpr static)) (Li addr)
        vExp cret Return rhs
  pure FunDef {label = Local name, ret = cret, entry, blocks}

vMain :: (Fresh :> es, Reader Statics :> es) => C.Exp -> Eff es (FunDef Id Id)
vMain main = do
  entry <- freshBlock "entry"
  statics <- M.toList <$> asks @Statics (`M.restrictKeys` freeVars main)
  let env = M.fromList $ [(static, SomeClass SGPR) | (static, _) <- statics]
  blocks <-
    execWriter . runReader env . evalBody
      $ block entry [] []
      $ vExp SVoid (Bind Nothing (pure Halt)) main
  pure FunDef {label = Global "hamal_start", ret = SVoid, entry, blocks}

virtualify :: (Fresh :> es) => C.Program -> Eff es (Program Id Id)
virtualify (C.Program statics heapBase fundefs main) = do
  (fundefs', main') <-
    runReader @Env M.empty
      $ runReader @Statics (M.map (fromMaybe undefined . simm) statics)
      $ (,) <$> traverse vFunc fundefs <*> vMain main
  pure $ Program heapBase fundefs' main'
