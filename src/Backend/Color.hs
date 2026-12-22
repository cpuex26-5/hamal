module Backend.Color (color) where

import Backend.Abi (Abi (..), fabi, xabi)
import Backend.Asm (Block (..), Callee, FReg, FunDef (..), Inst (..), Operand (..), Program, Stmt (..), Terminator (..), XReg (..), mapBlocks, mapFunDefs)
import Backend.Cfg (reversePostOrder)
import Backend.Liveness (NextUse (..), Occ (..), annotate, liveIns)
import Backend.ParallelMove (sequentialize)
import Data.Bifoldable (Bifoldable, bifoldr)
import Data.Bifunctor (Bifunctor, bimap, first, second)
import Data.Foldable (find, toList)
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Generic.Data (Generic, Generically (..))
import Name (Id)

data Bank r = Bank {abi :: Abi r, col :: M.Map Id r, busy :: S.Set r}

type Banks = (Bank XReg, Bank FReg)

data Coloring = Coloring {xcol :: M.Map Id XReg, fcol :: M.Map Id FReg}
  deriving stock (Show, Generic)
  deriving (Semigroup, Monoid) via Generically Coloring

color :: Program Id Id -> Program (Id, XReg) (Id, FReg)
color = mapFunDefs colorFun

colorFun :: FunDef Id Id -> FunDef (Id, XReg) (Id, FReg)
colorFun fun = rewrite (assign (annotate fun)) fun

atArgs :: Abi r -> [a] -> [(a, r)]
atArgs Abi {args} vars
  | length vars <= length args = zip vars args
  | otherwise = error "too many args"

assign :: FunDef Occ Occ -> Coloring
assign FunDef {entry, blocks} = foldl' assignBlock mempty (reversePostOrder entry blocks)
  where
    lins = liveIns $ M.map (bimap (.var) (.var)) blocks

    assignBlock Coloring {xcol, fcol} bid = Coloring xbank.col fbank.col
      where
        lin = lins M.! bid
        Block {xparams, fparams, body} = blocks M.! bid

        banks =
          ( prologue xabi xparams (Bank xabi xcol (busyFrom xcol))
          , prologue fabi fparams (Bank fabi fcol (busyFrom fcol))
          )
          where
            prologue :: (Ord r) => Abi r -> [Occ] -> Bank r -> Bank r
            prologue abi params bank
              | bid == entry = foldr (uncurry defAt) bank (atArgs abi params)
              | otherwise = foldr use argsIn params
              where
                argsIn = foldr def bank [occ {next = LiveOut} | occ <- params]
            busyFrom :: (Ord r) => M.Map Id r -> S.Set r
            busyFrom col = S.fromList $ M.elems $ M.restrictKeys col lin

        (xbank, fbank) = foldl' assignStmt banks body

    assignStmt banks@(xbank, fbank) = \case
      Let (Just (Gpr occ)) (Li 0) -> (defAt occ Zero xbank, fbank)
      Let dst inst -> defed (used banks)
        where
          used = each use inst
          defed = maybe id (each define) dst

          define :: (Ord r) => Occ -> Bank r -> Bank r
          define occ bank = case inst of
            Call {} -> defAt occ bank.abi.ret bank
            _ -> def occ bank

use :: (Ord r) => Occ -> Bank r -> Bank r
use Occ {var, next} bank@Bank {col, busy} = case next of
  At {}; LiveOut -> bank
  Never -> let c = col M.! var in bank {busy = S.delete c busy}

def :: (Ord r) => Occ -> Bank r -> Bank r
def occ bank@Bank {abi, busy}
  | Just reg <- find (`S.notMember` busy) abi.pool = defAt occ reg bank
  | otherwise = error "shortage of registers"

defAt :: (Ord r) => Occ -> r -> Bank r -> Bank r
defAt Occ {var, next} reg Bank {abi, col, busy} = case next of
  At {}; LiveOut -> Bank abi (M.insert var reg col) (S.insert reg busy)
  Never -> Bank abi (M.insert var reg col) busy

each :: (Bifoldable p) => (forall r. (Ord r) => Occ -> Bank r -> Bank r) -> p Occ Occ -> Banks -> Banks
each f p banks = bifoldr (first . f) (second . f) banks p

rewrite :: Coloring -> FunDef Id Id -> FunDef (Id, XReg) (Id, FReg)
rewrite Coloring {xcol, fcol} fundef@FunDef {blocks} = mapBlocks rewriteBlock fundef
  where
    xlook v = (v, xcol M.! v)
    flook v = (v, fcol M.! v)
    look :: (Bifunctor p) => p Id Id -> p (Id, XReg) (Id, FReg)
    look = bimap xlook flook
    copyArgs xs fs = copies Gpr xabi xcol xs <> copies Fpr fabi fcol fs

    invoke :: (Callee (Id, XReg) -> [(Id, XReg)] -> [(Id, FReg)] -> a) -> Callee Id -> [Id] -> [Id] -> ([Stmt (Id, XReg) (Id, FReg)], a)
    invoke mk callee xargs fargs = (copyArgs (xs <> toList callee') fs, mk callee' xs fs)
      where
        xs = atArgs xabi xargs
        fs = atArgs fabi fargs
        callee' = (,xabi.args !! length xargs) <$> callee

    rewriteBlock :: Block r Id Id -> Block r (Id, XReg) (Id, FReg)
    rewriteBlock Block {xparams, fparams, body, term} = Block xparams' fparams' (body' <> pre) term'
      where
        xparams' = xlook <$> xparams
        fparams' = flook <$> fparams
        body' = concatMap rewriteStmt body
        (pre, term') = rewriteTerm term

    rewriteStmt :: Stmt Id Id -> [Stmt (Id, XReg) (Id, FReg)]
    rewriteStmt (Let dst inst) = case inst of
      Call callee xargs fargs ->
        let (pre, call) = invoke Call callee xargs fargs
         in pre <> [Let (look <$> dst) call]
      _ -> [Let (look <$> dst) (look inst)]

    rewriteTerm :: Terminator r Id Id -> ([Stmt (Id, XReg) (Id, FReg)], Terminator r (Id, XReg) (Id, FReg))
    rewriteTerm = \case
      Jump j xargs fargs ->
        let xs = [(xa, xcol M.! xp) | (xp, xa) <- zip xparams xargs]
            fs = [(fa, fcol M.! fp) | (fp, fa) <- zip fparams fargs]
         in (copyArgs xs fs, Jump j xs fs)
        where
          Block {xparams, fparams} = blocks M.! j
      Ret (Gpr v) -> let t = (v, xabi.ret) in (copyArgs [t] [], Ret (Gpr t))
      Ret (Fpr v) -> let t = (v, fabi.ret) in (copyArgs [] [t], Ret (Fpr t))
      t@(Br {}; RetUnit; Halt) -> ([], look t)

copies :: (Ord r) => ((Id, r) -> Operand c (Id, XReg) (Id, FReg)) -> Abi r -> M.Map Id r -> [(Id, r)] -> [Stmt (Id, XReg) (Id, FReg)]
copies op abi col targets =
  [ Let (Just (op (v, dst))) (Mv (op (v, src)))
  | (dst, src) <- sequentialize abi.scratch moves
  , let v = if dst == abi.scratch then before M.! src else after M.! dst
  ]
  where
    moves = M.fromList [(r, col M.! v) | (v, r) <- targets]
    before = M.fromList [(col M.! v, v) | (v, _) <- targets]
    after = M.fromList [(dst, v) | (v, dst) <- targets]
