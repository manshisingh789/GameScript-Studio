module StateGraph
  ( StateMachine(..), SNode(..), SEdge(..)
  , extractMachines, exprText
  ) where

import AST
import Token (Position)
import Data.List (nub, sort, intercalate)
import Data.Maybe (mapMaybe)

data SNode = SNode
  { snValue :: Int
  , snLines :: [String]        -- print / npc.say text shown in this state
  } deriving (Show, Eq)

data SEdge = SEdge
  { seFrom  :: Int
  , seTo    :: Int
  , seLabel :: [String]        -- event, guards, message
  , sePos   :: Position        -- the assignment; use later to link to feature 2
  } deriving (Show, Eq)

data StateMachine = StateMachine
  { smVar   :: Ident
  , smInit  :: Maybe Int
  , smNodes :: [SNode]
  , smEdges :: [SEdge]
  } deriving (Show, Eq)

-- | Every variable that is tested with `== <int>` becomes a candidate machine.
extractMachines :: Program -> [StateMachine]
extractMachines prog =
  [ m | v <- nub (concatMap eqVars prog)
      , let m = buildMachine prog v
      , length (smNodes m) >= 2 ]

------------------------------------------------------------------------
-- Detection

eqTest :: Expr -> Maybe (Ident, Int)
eqTest (Binary Eq (Var v _) (LitInt n) _) = Just (v, n)
eqTest (Binary Eq (LitInt n) (Var v _) _) = Just (v, n)
eqTest _                                  = Nothing

eqVars :: Stmt -> [Ident]
eqVars (If c t me _)   = [v | Just (v, _) <- [eqTest c]]
                         ++ concatMap eqVars t ++ maybe [] (concatMap eqVars) me
eqVars (OnEvent _ b _) = concatMap eqVars b
eqVars _               = []

knownValues :: Program -> Ident -> [Int]
knownValues prog v = sort . nub $ concatMap go prog
  where
    go (Decl i _ (LitInt n) _)        | i == v = [n]
    go (Assign (Var i _) (LitInt n) _) | i == v = [n]
    go (If c t me _) = [n | Just (i, n) <- [eqTest c], i == v]
                       ++ concatMap go t ++ maybe [] (concatMap go) me
    go (OnEvent _ b _) = concatMap go b
    go _ = []

------------------------------------------------------------------------
-- Extraction

data Ctx = Ctx
  { cSrc    :: [Int]      -- values v may have here ([] = unknown)
  , cGuards :: [String]
  , cEvent  :: String
  }

buildMachine :: Program -> Ident -> StateMachine
buildMachine prog v = StateMachine v initV nodes edges
  where
    vals    = knownValues prog v
    initV   = case [n | Decl i _ (LitInt n) _ <- prog, i == v] of
                (n:_) -> Just n
                []    -> Nothing
    results = [ walkBody v vals (Ctx [] [] (eventName spec)) body
              | OnEvent spec body _ <- prog ]
    edges   = nub (concatMap fst results)
    texts   = concatMap snd results
    nodes   = [ SNode n (nub [t | (m, t) <- texts, m == n]) | n <- vals ]

eventName :: EventSpec -> String
eventName (KeyPress k)        = "key_press " ++ k
eventName (GenericEvent n _)  = n

walkBody :: Ident -> [Int] -> Ctx -> [Stmt] -> ([SEdge], [(Int, String)])
walkBody v vals = go False
  where
    go _ _ [] = ([], [])
    go moved ctx (s:rest) = case s of
      -- v = <literal>: one edge per possible source value.
      -- Prints after it in the same block become the edge's message.
      Assign (Var i _) (LitInt m) pos | i == v ->
        let notes   = mapMaybe stmtText rest
            es      = [ SEdge n m (edgeLabel ctx notes) pos | n <- cSrc ctx ]
            (e2,p2) = go True ctx rest
        in (es ++ e2, p2)

      If c t me _ ->
        let (tCtx, eCtx) = branchCtxs c ctx
            (e1, p1) = go False tCtx t
            (e3, p3) = maybe ([], []) (go False eCtx) me
            (e2, p2) = go moved ctx rest
        in (e1 ++ e3 ++ e2, p1 ++ p3 ++ p2)

      _ -> let (e2, p2) = go moved ctx rest
           in case stmtText s of
                Just t | not moved -> (e2, [(n, t) | n <- cSrc ctx] ++ p2)
                _                  -> (e2, p2)

    branchCtxs c ctx = case eqTest c of
      Just (i, n) | i == v ->
        ( ctx { cSrc = [n] }
        , ctx { cSrc = filter (/= n) vals } )
      _ -> let g = exprText c
           in ( ctx { cGuards = cGuards ctx ++ [g] }
              , ctx { cGuards = cGuards ctx ++ ["not (" ++ g ++ ")"] } )

edgeLabel :: Ctx -> [String] -> [String]
edgeLabel ctx notes =
  [cEvent ctx]
  ++ [intercalate " && " (cGuards ctx) | not (null (cGuards ctx))]
  ++ [intercalate " " notes | not (null notes)]

stmtText :: Stmt -> Maybe String
stmtText (ExprStmt (Call (Var "print" _) [LitStr s] _)) = Just s
stmtText (ExprStmt (Call (Member (Var "npc" _) "say" _) [LitStr s] _)) = Just s
stmtText _ = Nothing

------------------------------------------------------------------------
-- Pretty printer for guard conditions

exprText :: Expr -> String
exprText e = case e of
  LitInt n        -> show n
  LitStr s        -> show s
  LitBool b       -> if b then "true" else "false"
  Var i _         -> i
  Member o i _    -> exprText o ++ "." ++ i
  Unary Neg x _   -> "-" ++ exprText x
  Unary Not x _   -> "!" ++ exprText x
  Binary op l r _ -> exprText l ++ " " ++ opText op ++ " " ++ exprText r
  Call f args _   -> exprText f ++ "(" ++ intercalate ", " (map exprText args) ++ ")"

opText :: BinOp -> String
opText op = case op of
  Add -> "+"; Sub -> "-"; Mul -> "*"; Div -> "/"; Mod -> "%"
  Eq -> "=="; NotEq -> "!="; Lt -> "<"; Gt -> ">"; Le -> "<="; Ge -> ">="
  And -> "&&"; Or -> "||"