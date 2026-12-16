module Backend.Opt.DDE (deadDefElim) where

import Backend.Asm (Block (..), FunDef (..), Inst (..), Program (..), Stmt (..), Terminator (..), unwrapOp)
import Data.Bifoldable (biList)
import Data.Foldable (Foldable (toList))
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Name (Id)

hasEffect :: Inst c x f -> Bool
hasEffect = \case
  Store {} -> True
  Call {} -> True
  Spill {} -> True
  Alloc {} -> True
  AllocDyn {} -> True
  In {} -> True
  Out {} -> True
  _ -> False

deadDefElim :: Program Id Id -> Program Id Id
deadDefElim Program {heapBase, fundefs, main} = Program heapBase (deadDefElimF <$> fundefs) (deadDefElimF main)

deadDefElimF :: FunDef Id Id -> FunDef Id Id
deadDefElimF FunDef {label, ret, entry, blocks} = FunDef label ret entry (M.map elim blocks)
  where
    elim block =
      block
        { body =
            [ stmt
            | stmt@(Let dst inst) <- block.body
            , hasEffect inst
                || ( case dst of
                       Just d -> unwrapOp d `S.member` lives
                       Nothing -> True
                   )
            ]
        }

    lives = go S.empty root
    root =
      concat
        [ biList inst
        | (_, Block {body}) <- M.toList blocks
        , Let _ inst <- body
        , hasEffect inst
        ]
        <> concat
          [ case term of
              Jump _ xargs fargs -> xargs <> fargs
              Br _ lhs rhs _ _ -> [lhs, rhs]
              Ret r -> [unwrapOp r]
              TailCall callee xargs fargs -> toList callee <> xargs <> fargs
              RetUnit; Halt -> []
          | (_, Block {term}) <- M.toList blocks
          ]

    go = foldl' step
    step s var
      | var `S.member` s = s
      | otherwise = go (S.insert var s) (M.findWithDefault [] var depends)
    depends =
      M.fromListWith
        (<>)
        [ (unwrapOp dst, [src])
        | (_, Block {body}) <- M.toList blocks
        , Let (Just dst) inst <- body
        , src <- biList inst
        ]
