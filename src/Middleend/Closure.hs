module Middleend.Closure (Closure (..), Exp (..), Captured (..), FunDef (..), Program (..), closureConvert, freeVars) where

import Basic (Binder (..), PrimOp (..))
import Control.Monad (forM)
import Data.Bifunctor (second)
import Data.Functor (($>))
import Data.Int (Int32)
import Data.List (sortOn)
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Data.Traversable (mapAccumL)
import Effectful (Eff, (:>))
import Effectful.Output.Static.Local.List (Output, output, runOutput)
import Effectful.Reader.Static (Reader, asks, local, runReader)
import Fixpoint (fixpoint)
import Log (Log, logMsg)
import Middleend.KNormal (FunBind (..))
import Middleend.KNormal qualified as K
import Name (Id, Label (Local))
import Pretty qualified as P
import Prettyprinter (Pretty (..), group, hardline, hsep, nest, parens, tupled, vsep, (<+>))
import Type (Type)

data Closure = Closure
  { entry :: Label
  , actualFv :: [Binder Id Type]
  }
  deriving stock (Eq, Show)

instance Pretty Closure where
  pretty Closure {entry, actualFv} = "closure" <+> pretty entry <+> P.braced (pretty . (.name) <$> actualFv)

data Exp
  = Unit
  | Bool Bool
  | Int Int32
  | Float Float
  | Var Id
  | PrimOp (PrimOp Id)
  | AppDir Label [Id]
  | AppCls Id [Id]
  | Jump Id [Id]
  | If Id Exp Exp
  | Let (Binder Id Type) Exp Exp
  | LetCls (Binder Id Type) Closure Exp
  | LetJoin (FunBind Exp) Exp
  | LetTuple [Binder Id Type] Id Exp
  deriving stock (Eq, Show)

instance Pretty Exp where
  pretty = \case
    Unit -> "()"
    Bool b -> pretty b
    Int int -> pretty int
    Float float -> pretty float
    Var ident -> pretty ident
    PrimOp op -> pretty op
    AppDir fun args -> hsep (pretty fun : (pretty <$> args))
    AppCls fun args -> hsep (pretty fun : (pretty <$> args))
    Jump j args -> hsep ("jump" : P.target j : (pretty <$> args))
    If cnd thn els -> P.ifThenElse (pretty cnd) (pretty thn) (pretty els)
    Let binder rhs body -> P.letIn (pretty binder) (pretty rhs) (pretty body)
    LetCls binder closure body -> P.letIn (pretty binder) (pretty closure) (pretty body)
    LetJoin FunBind {name, params, ret, rhs} body ->
      P.letFun "let join" (P.target name) (parens . pretty <$> params) (pretty ret) (pretty rhs) (pretty body)
    LetTuple binders rhs body -> P.letIn (tupled (pretty <$> binders)) (pretty rhs) (pretty body)

data Captured = Captured
  { self :: Id
  , formalFv :: [Binder Id Type]
  }
  deriving stock (Eq, Show)

data FunDef = FunDef
  { name :: Id
  , params :: [Binder Id Type]
  , captured :: Maybe Captured
  , ret :: Type
  , rhs :: Exp
  }
  deriving stock (Eq, Show)

instance Pretty FunDef where
  pretty FunDef {name, params, captured, ret, rhs} = nest 2 (header <> hardline <> pretty rhs)
    where
      header =
        group . nest 2 $
          vsep
            [ "fundef" <+> pretty name
            , P.braced (pretty <$> maybe [] (.formalFv) captured) <+> ":" <+> pretty ret
            , hsep (parens . pretty <$> params) <+> "="
            ]

data Program = Program
  { statics :: M.Map Id Int32
  , heapBase :: Int32
  , fundefs :: [FunDef]
  , main :: Exp
  }
  deriving stock (Eq, Show)

instance Pretty Program where
  pretty Program {statics, fundefs, main} =
    P.paragraphs $
      [vsep (static <$> sortOn snd (M.toList statics)) | not (M.null statics)]
        <> (pretty <$> fundefs)
        <> [nest 2 ("main =" <> hardline <> pretty main)]
    where
      static (ident, addr) = "static" <+> pretty ident <+> "=" <+> pretty addr

freeVars :: Exp -> S.Set Id
freeVars = \case
  (Unit; Bool {}; Int {}; Float {}) -> S.empty
  Var ident -> S.singleton ident
  PrimOp op -> foldMap S.singleton op
  AppDir _ args -> S.fromList args
  AppCls cls args -> S.fromList $ cls : args
  Jump join args -> S.fromList $ join : args
  If cnd thn els -> S.singleton cnd <> freeVars thn <> freeVars els
  Let binder rhs body -> S.delete binder.name (freeVars rhs <> freeVars body)
  LetCls Binder {name} Closure {actualFv} body -> S.delete name (S.fromList ((.name) <$> actualFv) <> freeVars body)
  LetJoin FunBind {name, params, rhs} body -> (freeVars rhs S.\\ S.fromList (name : ((.name) <$> params))) <> S.delete name (freeVars body)
  LetTuple binders rhs body -> (S.singleton rhs <> freeVars body) S.\\ S.fromList ((.name) <$> binders)

knownFuns :: S.Set Id -> K.Exp -> S.Set Id
knownFuns statics kexp = M.keysSet (fixpoint step top)
  where
    top = go kexp
      where
        go = \case
          (K.Unit; K.Bool {}; K.Int {}; K.Float {}; K.Var {}; K.PrimOp {}; K.App {}; K.Jump {}) -> M.empty
          K.If _ thn els -> go thn <> go els
          K.Let _ rhs body -> go rhs <> go body
          K.LetRec fb@FunBind {name, rhs} body -> M.singleton name fb <> go rhs <> go body
          K.LetJoin FunBind {rhs} body -> go rhs <> go body
          K.LetTuple _ _ body -> go body

    step known = M.filter (\FunBind {params, rhs} -> fvK (M.keysSet known) rhs `S.isSubsetOf` S.fromList ((.name) <$> params)) known
    fvK known expr = go expr S.\\ statics
      where
        isKnown f = f `S.member` known
        go = \case
          (K.Unit; K.Bool {}; K.Int {}; K.Float {}) -> S.empty
          K.Var ident -> S.singleton ident
          K.PrimOp op -> foldMap S.singleton op
          K.App fun args | isKnown fun -> S.fromList args
          K.App fun args -> S.fromList $ fun : args
          K.Jump join args -> S.fromList $ join : args
          K.If cnd thn els -> S.singleton cnd <> go thn <> go els
          K.Let binder rhs body -> go rhs <> (S.delete binder.name (go body))
          K.LetJoin FunBind {name, params, rhs} body -> (go rhs S.\\ S.fromList (name : ((.name) <$> params))) <> S.delete name (go body)
          K.LetRec FunBind {name, params, rhs} body
            | name `S.member` fvBody -> S.delete name $ actualFv <> fvBody
            | otherwise -> fvBody
            where
              fvBody = go body
              actualFv = go rhs S.\\ S.fromList (name : ((.name) <$> params))
          K.LetTuple binders rhs body -> S.singleton rhs <> go body S.\\ S.fromList ((.name) <$> binders)

staticAlloc :: K.Exp -> (Int32, M.Map Id Int32)
staticAlloc = second M.fromList . mapAccumL (\offset (ident, size) -> (offset + size, (ident, offset))) 0 . go M.empty
  where
    go consts = \case
      (K.Unit; K.Bool {}; K.Int {}; K.Float {}; K.Var {}; K.PrimOp {}; K.If {}; K.App {}; K.Jump {}) -> []
      K.Let binder (K.Int n) body -> go (M.insert binder.name n consts) body
      K.Let binder (K.PrimOp (Array size _)) body | Just n <- M.lookup size consts -> (binder.name, n * 4) : go consts body
      K.Let binder (K.PrimOp (Tuple idents)) body -> (binder.name, fromIntegral (length idents) * 4) : go consts body
      K.Let _ _ body -> go consts body
      K.LetRec _ body -> go consts body
      K.LetJoin _ body -> go consts body
      K.LetTuple _ _ body -> go consts body

type Env = M.Map Id Type

closureConvert :: (Log :> es) => K.Exp -> Eff es Program
closureConvert kexp = do
  (main, fundefs) <- runOutput $ runReader @Env M.empty $ go kexp
  pure $ Program statics heapBase fundefs main
  where
    (heapBase, statics) = staticAlloc kexp
    known = knownFuns (M.keysSet statics) kexp
    with binder = M.insert binder.name binder.ty
    lookupM name = M.findWithDefault (error $ "closure(unreachable): " <> show name) name

    go :: (Output FunDef :> es, Reader (M.Map Id Type) :> es, Log :> es) => K.Exp -> Eff es Exp
    go = \case
      K.Unit -> pure Unit
      K.Bool b -> pure $ Bool b
      K.Int int -> pure $ Int int
      K.Float float -> pure $ Float float
      K.Var ident -> pure $ Var ident
      K.PrimOp op -> pure $ PrimOp op
      K.App fun args | fun `S.member` known -> logMsg ("directly applying: " <> show (K.App fun args)) $> AppDir (Local fun) args
      K.App fun args -> pure $ AppCls fun args
      K.Jump join args -> pure $ Jump join args
      K.If cnd thn els -> If cnd <$> go thn <*> go els
      K.Let binder rhs body -> Let binder <$> go rhs <*> local (with binder) (go body)
      K.LetRec fb@FunBind {name, params, ret, rhs} body -> do
        let binder = Binder name (K.funType fb)
        rhs' <- local (foldMap with (binder : params)) (go rhs)
        body' <- local (with binder) (go body)
        let fv = S.toList $ freeVars rhs' S.\\ M.keysSet statics S.\\ S.fromList (binder.name : ((.name) <$> params))
        typedFv <- local (with binder) $ forM fv \nam -> asks (Binder nam . lookupM nam)
        if binder.name `S.member` freeVars body'
          then do
            logMsg $ "making closure: " <> show binder
            output $ FunDef {name, params, captured = Just (Captured binder.name typedFv), ret, rhs = rhs'}
            pure $ LetCls binder Closure {entry = Local binder.name, actualFv = typedFv} body'
          else do
            logMsg $ "eliminating closure: " <> show binder
            output $ FunDef {name, params, captured = Nothing, ret, rhs = rhs'}
            pure body'
      K.LetJoin FunBind {name, params, ret, rhs} body -> do
        rhs' <- local (foldMap with params) (go rhs)
        LetJoin FunBind {name, params, ret, rhs = rhs'} <$> go body
      K.LetTuple binders rhs body -> LetTuple binders rhs <$> local (foldMap with binders) (go body)
