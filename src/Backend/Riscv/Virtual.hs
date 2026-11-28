module Backend.Riscv.Virtual (virtualify) where

import Backend.Riscv.Asm (Block (..), BlockId (..), Callee (..), FunDef (..), Inst (..), Operand (..), Program (..), RegClass (..), SingClass (..), SomeClass (..), Stmt (..), Terminator (..), expect)
import Basic (Binder (..), Rel (..))
import Basic qualified as B
import Data.Bool (bool)
import Data.Foldable (for_, traverse_)
import Data.Functor ((<&>))
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe)
import Data.Type.Equality ((:~:) (Refl))
import Effectful (Eff, (:>))
import Effectful.Reader.Static (Reader, ask, asks, local, runReader)
import Effectful.State.Static.Local (State, get, modify, put, runState)
import Effectful.Writer.Static.Local (Writer, execWriter, tell)
import GHC.Float (castFloatToWord32)
import Middleend.Closure (Captured (..), Closure (..), freeVars)
import Middleend.Closure qualified as C
import Name (Fresh, Id, Label (..), Symbol, fresh)
import Type qualified as T

freshBlock :: (Fresh :> es) => Symbol -> Eff es BlockId
freshBlock = fmap BlockId . fresh

classOf :: T.Type -> SomeClass
classOf (T.Type ty) = case ty of
  T.Unit -> SomeClass SVoid
  T.Float -> SomeClass SFPR
  _ -> SomeClass SGPR

type Env = M.Map Id SomeClass

type Statics = M.Map Id Int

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
  SGPR -> Just (OpX ident)
  SFPR -> Just (OpF ident)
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
    OpX x -> Jump j [x] []
    OpF f -> Jump j [] [f]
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
  (_, SGPR) -> do t <- fresh "t"; let op = OpX t in emit (Let (Just op) inst) *> deliver k op
  (_, SFPR) -> do t <- fresh "t"; let op = OpF t in emit (Let (Just op) inst) *> deliver k op

vExp :: (Fresh :> es, Reader Env :> es, Reader Statics :> es, Writer (Blocks r) :> es, State Body :> es) => SingClass c -> Cont es c r -> C.Exp -> Eff es (Terminator r Id Id)
vExp c k cexp = do
  statics <- ask
  case cexp of
    C.Unit | Refl <- expect c SVoid -> deliverUnit k
    C.Bool b | Refl <- expect c SGPR -> yield c k (Li (bool 0 1 b))
    C.Int n | Refl <- expect c SGPR -> yield c k (Li n)
    C.Float f | Refl <- expect c SFPR -> do
      bits <- fresh "bits"
      emit $ Let (Just (OpX bits)) (Li (fromIntegral (castFloatToWord32 f)))
      yield c k (FloatOfBits bits)
    C.Var name -> case c of
      SVoid -> deliverUnit k
      SGPR -> deliver k (OpX name)
      SFPR -> deliver k (OpF name)
    C.PrimOp op -> vPrimOp c k op
    C.If cnd thn els -> do
      tl <- freshBlock "then"
      el <- freshBlock "else"
      k' <- case k of
        (Return; Join {}) -> pure k
        Bind dst suf -> do
          j <- freshBlock "join"
          let (xparams, fparams) = case dst of
                Just (OpX x) -> ([x], [])
                Just (OpF f) -> ([], [f])
                Nothing -> ([], [])
          block j xparams fparams suf
          pure (Join j)
      block tl [] [] (vExp c k' thn)
      block el [] [] (vExp c k' els)
      zero <- fresh "zero"
      emit $ Let (Just (OpX zero)) (Li 0)
      pure $ Br Neq cnd zero tl el
    C.Let binder (C.PrimOp (B.Tuple idents)) body | Just base <- M.lookup binder.name statics -> do
      classes <- traverse classOfVar idents
      emit $ Let (Just (OpX binder.name)) (Li base)
      for_ (zip3 idents classes [0, 4 ..]) \(name, SomeClass c', offset) ->
        for_ (operand c' name) \op ->
          emit $ Let Nothing (Store op offset binder.name)
      local @Env (M.insert binder.name (SomeClass SGPR)) (vExp c k body)
    C.Let binder (C.PrimOp (B.Array size initial)) body | Just base <- M.lookup binder.name statics -> do
      emit $ Let (Just (OpX binder.name)) (Li base)
      fillings <- fill binder.name size initial
      traverse_ emit fillings
      local @Env (M.insert binder.name (SomeClass SGPR)) (vExp c k body)
    C.Let binder rhs body | SomeClass c' <- classOf binder.ty -> do
      let body' = local (M.insert binder.name (SomeClass c')) (vExp c k body)
      vExp c' (Bind (operand c' binder.name) body') rhs
    C.LetTuple binders rhs body -> do
      for_ (zip binders [0, 4 ..]) \(Binder {name, ty}, offset) -> case classOf ty of
        SomeClass SGPR -> emit $ Let (operand SGPR name) (Lw offset rhs)
        SomeClass SFPR -> emit $ Let (operand SFPR name) (FLw offset rhs)
        SomeClass SVoid -> pure ()
      local (M.union (M.fromList [(b.name, classOf b.ty) | b <- binders])) (vExp c k body)
    C.LetCls binder Closure {entry, actualFv} body -> do
      code <- fresh "code"
      emit $ Let (operand SGPR binder.name) (Alloc (4 * length actualFv + 4))
      emit $ Let (operand SGPR code) (La entry)
      emit $ Let Nothing (Store (OpX code) 0 binder.name)
      for_ (zip actualFv [4, 8 ..]) \(Binder {name, ty}, offset) -> case classOf ty of
        SomeClass SGPR -> emit $ Let Nothing (Store (OpX name) offset binder.name)
        SomeClass SFPR -> emit $ Let Nothing (Store (OpF name) offset binder.name)
        SomeClass SVoid -> pure ()
      local (M.insert binder.name (SomeClass SGPR)) (vExp c k body)
    C.AppDir label args -> do
      cargs <- traverse (\arg -> (arg,) <$> classOfVar arg) args
      let (xargs, fargs) = partitionByClass cargs
      yield c k (Call (Direct label) xargs fargs)
    C.AppCls closure args -> do
      cargs <- traverse (\arg -> (arg,) <$> classOfVar arg) args
      let (xargs, fargs) = partitionByClass cargs
      code <- fresh "code"
      emit $ Let (Just (OpX code)) (Lw 0 closure)
      yield c k (Call (Indirect code) (xargs <> [closure]) fargs)

fill :: (Fresh :> es, Reader Env :> es) => Id -> Id -> Id -> Eff es [Stmt Id Id]
fill arr size initial = do
  bits <- fresh "bits"
  classOfVar initial <&> \case
    SomeClass SVoid -> []
    SomeClass SGPR -> [call initial]
    SomeClass SFPR -> [Let (Just (OpX bits)) (BitsOfFloat initial), call bits]
  where
    call val = Let Nothing (Call (Direct (Global "hamal_fill")) [arr, size, val] [])

vPrimOp :: forall c es r. (Fresh :> es, Reader Env :> es, Writer (Blocks r) :> es, Reader Statics :> es, State Body :> es) => SingClass c -> Cont es c r -> B.PrimOp Id -> Eff es (Terminator r Id Id)
vPrimOp c k = \case
  B.Not b | Refl <- expect c SGPR -> yield c k (Xori b 1)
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
  B.Floor f | Refl <- expect c SFPR -> do
    rounded <- fresh "rounded"
    casted <- fresh "casted"
    flag <- fresh "flag"
    zero <- fresh "zero"

    ans <- fresh "ans"
    join <- freshBlock "join"
    block join [] [ans] (deliver k (OpF ans))

    keep <- freshBlock "keep"
    block @es @r keep [] [] $
      pure (Jump join [] [casted])

    dec <- fresh "dec"
    deccasted <- fresh "deccasted"
    withDec <- freshBlock "decrement"
    block @es @r withDec [] [] do
      emit $ Let (Just (OpX dec)) (Addi rounded (-1))
      emit $ Let (Just (OpF deccasted)) (FloatOfInt dec)
      pure (Jump join [] [deccasted])

    emit $ Let (Just (OpX rounded)) (IntOfFloat f)
    emit $ Let (Just (OpF casted)) (FloatOfInt rounded)
    emit $ Let (Just (OpX flag)) (Fle casted f)
    emit $ Let (Just (OpX zero)) (Li 0)
    pure (Br Neq flag zero join withDec)
  B.Set cmp lhs rhs | Refl <- expect c SGPR -> case cmp of
    B.ICmp rel -> case rel of
      Eq -> via Seqz (Xor lhs rhs)
      Neq -> via Snez (Xor lhs rhs)
      Lt -> yield c k (Slt lhs rhs)
      Le -> via (`Xori` 1) (Slt rhs lhs)
      Gt -> yield c k (Slt rhs lhs)
      Ge -> via (`Xori` 1) (Slt lhs rhs)
    B.FCmp rel -> case rel of
      Eq -> yield c k (Feq lhs rhs)
      Neq -> via (`Xori` 1) (Feq lhs rhs)
      Lt -> yield c k (Flt lhs rhs)
      Le -> yield c k (Fle lhs rhs)
      Gt -> yield c k (Flt rhs lhs)
      Ge -> yield c k (Fle rhs lhs)
    where
      via cont inst = do
        t <- fresh "via"
        emit $ Let (Just (OpX t)) inst
        yield c k (cont t)
  B.Tuple idents | Refl <- expect c SGPR -> do
    tuple <- fresh "tuple"
    emit $ Let (Just (OpX tuple)) (Alloc (4 * length idents))
    classes <- traverse (asks @Env . M.findWithDefault (error "unreachable")) idents
    for_ (zip3 idents classes [0, 4 ..]) \(x, SomeClass c', offset) ->
      for_ (operand c' x) \op ->
        emit $ Let Nothing (Store op offset tuple)
    yield c k (Mv (OpX tuple))
  B.Array size initial | Refl <- expect c SGPR -> do
    bytes <- fresh "bytes"
    emit $ Let (Just (OpX bytes)) (Slli size 2)
    arr <- fresh "arr"
    emit $ Let (Just (OpX arr)) (AllocDyn bytes)
    fillings <- fill arr size initial
    traverse_ emit fillings
    yield c k (Mv (OpX arr))
  B.Get arr idx -> do
    baseM <- asks @Statics (M.lookup arr)
    offset <- fresh "offset"
    addr <- fresh "addr"
    emit $ Let (Just (OpX offset)) (Slli idx 2)
    emit $ Let (Just (OpX addr)) (maybe (Add offset arr) (Addi offset) baseM)
    case c of
      SGPR -> yield c k (Lw 0 addr)
      SFPR -> yield c k (FLw 0 addr)
      SVoid -> deliverUnit k
  B.Put arr idx rhs | Refl <- expect c SVoid -> do
    baseM <- asks @Statics (M.lookup arr)
    offset <- fresh "offset"
    addr <- fresh "addr"
    SomeClass crhs <- classOfVar rhs
    case operand crhs rhs of
      Nothing -> deliverUnit k
      Just op -> do
        emit $ Let (Just (OpX offset)) (Slli idx 2)
        emit $ Let (Just (OpX addr)) (maybe (Add offset arr) (Addi offset) baseM)
        yield c k (Store op 0 addr)
  B.FloatOfInt n | Refl <- expect c SFPR -> yield c k (FloatOfInt n)
  B.IntOfFloat f | Refl <- expect c SGPR -> yield c k (IntOfFloat f)
  B.In {} | Refl <- expect c SGPR -> do
    base <- fresh "base"
    emit $ Let (Just (OpX base)) (Li mmioBase)
    yield c k (In base)
  B.Out x | Refl <- expect c SVoid -> do
    base <- fresh "base"
    emit $ Let (Just (OpX base)) (Li mmioBase)
    yield c k (Out base x)
  B.Coerce x ->
    classOfVar x >>= \(SomeClass c') -> case (c', c) of
      (SGPR, SGPR) -> yield c k $ Mv (OpX x)
      (SFPR, SFPR) -> yield c k $ Mv (OpF x)
      (SGPR, SFPR) -> yield c k $ FloatOfBits x
      (SFPR, SGPR) -> yield c k $ BitsOfFloat x
      (_, SVoid) -> deliverUnit k
      (SVoid, _) -> error "coerce: unit has no bits"
  where
    mmioBase = 0xffff0000

evalBody :: (Show a) => Eff (State Body : es) a -> Eff es a
evalBody =
  fmap
    ( \(a, s') -> case s' of
        [] -> a
        _ -> error $ "unreachable(evalBody): remain stmts" <> show a
    )
    . runState []

vFunc :: (Fresh :> es, Reader Statics :> es) => C.FunDef -> Eff es (FunDef Id Id)
vFunc C.FunDef {binder, params, captured, rhs} = case binder.ty of
  T.Type (T.Fun _ ret) | SomeClass cret <- classOf (T.Type ret) -> do
    statics <- M.toList <$> asks @Statics (`M.restrictKeys` freeVars rhs)
    let formalFv = maybe [] (.formalFv) captured
        self = maybe [] (pure . (.self)) captured
        env =
          M.fromList $
            [(name, SomeClass SGPR) | name <- self]
              <> [(b.name, classOf b.ty) | b <- params <> formalFv]
              <> [(static, SomeClass SGPR) | (static, _) <- statics]
        (xparams, fparams) = partitionByClass [(b.name, classOf b.ty) | b <- params]
    entry <- freshBlock "entry"
    blocks <-
      execWriter . runReader env . evalBody $
        block entry (xparams <> self) fparams do
          for_ (zip formalFv [4, 8 ..]) \(Binder {name, ty}, offset) -> case classOf ty of
            SomeClass SGPR -> emit $ Let (Just (OpX name)) (Lw offset binder.name)
            SomeClass SFPR -> emit $ Let (Just (OpF name)) (FLw offset binder.name)
            SomeClass SVoid -> pure ()
          for_ statics \(name, addr) ->
            emit $ Let (Just (OpX name)) (Li addr)
          vExp cret Return rhs
    pure FunDef {label = Local binder.name, ret = cret, entry, blocks}
  _ -> error "unreachable(vFunc): rhs of FunDef is not a function."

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
      $ runReader @Statics statics
      $ (,) <$> traverse vFunc fundefs <*> vMain main
  pure $ Program heapBase fundefs' main'
