module Backend.Spill (spill) where

import Backend.Asm (Block (..), FunDef (..), Inst (..), Operand (..), Program (..), Slot (..), Stmt (..), Terminator (..), unwrapOp)
import Data.Bifoldable (Bifoldable (bifoldMap))
import Data.Bifunctor (bimap)
import Data.Foldable (toList)
import Data.Map.Strict qualified as M
import Effectful (Eff, (:>))
import Name (Fresh, Id, refresh)

spill :: (Fresh :> es) => Program Id Id -> Eff es (Program Id Id)
spill Program {heapBase, fundefs, main} = Program heapBase <$> traverse spillFun fundefs <*> spillFun main

spillFun :: (Fresh :> es) => FunDef Id Id -> Eff es (FunDef Id Id)
spillFun FunDef {label, ret, entry, blocks} = FunDef label ret entry <$> traverse spillBlock blocks

spillBlock :: (Fresh :> es) => Block c Id Id -> Eff es (Block c Id Id)
spillBlock Block {xparams, fparams, body, term} = do
  let prologue =
        [Let Nothing (Spill (SpillSlot xparam) (Gpr xparam)) | xparam <- xparams]
          <> [Let Nothing (Spill (SpillSlot fparam) (Fpr fparam)) | fparam <- fparams]
  body' <- concat <$> traverse spillStmt body
  (epilogue, term') <- spillTerm term
  pure $ Block xparams fparams (prologue <> body' <> epilogue) term'

spillStmt :: (Fresh :> es) => Stmt Id Id -> Eff es [Stmt Id Id]
spillStmt (Let dst inst) = do
  (reloads, subst) <- reload (operands inst)
  pure $
    reloads
      <> [Let dst $ bimap (subst M.!) (subst M.!) inst]
      <> [Let Nothing $ Spill (SpillSlot (unwrapOp d)) d | Just d <- pure dst]

spillTerm :: (Fresh :> es) => Terminator r Id Id -> Eff es ([Stmt Id Id], Terminator r Id Id)
spillTerm = \case
  Jump j xargs fargs -> do
    (reloads, subst) <- reload (xargs, fargs)
    pure (reloads, Jump j ((subst M.!) <$> xargs) ((subst M.!) <$> fargs))
  Br rel lhs rhs thn els -> do
    (reloads, subst) <- reload ([lhs, rhs], [])
    pure (reloads, Br rel (subst M.! lhs) (subst M.! rhs) thn els)
  Ret ret -> do
    (reloads, subst) <- reload (operands ret)
    pure (reloads, Ret (bimap (subst M.!) (subst M.!) ret))
  TailCall callee xargs fargs -> do
    (reloads, subst) <- reload (toList callee <> xargs, fargs)
    pure (reloads, TailCall ((subst M.!) <$> callee) ((subst M.!) <$> xargs) ((subst M.!) <$> fargs))
  t@(RetUnit; Halt) -> pure ([], t)

operands :: (Bifoldable bf) => bf x f -> ([x], [f])
operands = bifoldMap (\x -> ([x], [])) (\f -> ([], [f]))

reload :: (Fresh :> es) => ([Id], [Id]) -> Eff es ([Stmt Id Id], M.Map Id Id)
reload (xargs, fargs) = do
  xpairs <- traverse (\src -> (src,) <$> refresh src) xargs
  fpairs <- traverse (\src -> (src,) <$> refresh src) fargs
  pure
    ( [Let (Just (Gpr dst)) (Reload (SpillSlot src)) | (src, dst) <- xpairs]
        <> [Let (Just (Fpr dst)) (Reload (SpillSlot src)) | (src, dst) <- fpairs]
    , M.fromList $ xpairs <> fpairs
    )
