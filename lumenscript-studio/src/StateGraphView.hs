module StateGraphView (machinesHtml) where

import StateGraph
import Data.List (intercalate)

-- | (machine, current value of its variable, last transition taken)
type View = (StateMachine, Maybe Int, Maybe (Int, Int))

machinesHtml :: [View] -> String
machinesHtml [] =
  "<i>No state machine detected. Use a variable with <code>if x == 0: {...}</code> "
  ++ "and assign it new literal values (e.g. <code>x = 1</code>).</i>"
machinesHtml vs = concatMap one vs
  where
    one (m, cur, lastE) =
      "<h3>State machine over <code>" ++ esc (smVar m) ++ "</code> ("
      ++ show (length (smNodes m)) ++ " states, "
      ++ show (length (smEdges m)) ++ " transitions)</h3>"
      ++ renderMachine m cur lastE

nodeW, gapX, pad :: Int
nodeW = 200; gapX = 170; pad = 40

renderMachine :: StateMachine -> Maybe Int -> Maybe (Int, Int) -> String
renderMachine m cur lastE = concat
  [ "<svg xmlns='http://www.w3.org/2000/svg' width='", show totalW
  , "' height='", show totalH, "' viewBox='0 0 ", show totalW, " ", show totalH
  , "' style='font-family:monospace;font-size:12px;max-width:100%'>"
  , defs
  , concatMap drawEdge placed
  , concatMap drawNode (zip [0 ..] nodes)
  , "</svg>" ]
  where
    nodes = smNodes m
    nodeLines n = concatMap (wrapText 24) (snLines n)
    nodeH   = 36 + 15 * maximum (1 : map (length . nodeLines) nodes)
    totalW  = 2 * pad + nodeW + (length nodes - 1) * (nodeW + gapX)

    idx v = lookup v (zip (map snValue nodes) [0 :: Int ..])
    leftX i   = pad + i * (nodeW + gapX)
    centerX i = leftX i + nodeW `div` 2

    resolved = [ (e, i, j) | e <- smEdges m
                           , Just i <- [idx (seFrom e)]
                           , Just j <- [idx (seTo e)] ]
    ups   = [ x | x@(_, i, j) <- resolved, i <= j ]
    downs = [ x | x@(_, i, j) <- resolved, i >  j ]
    placed = [ (e, i, j, up, k)
             | (up, es) <- [(True, ups), (False, downs)]
             , (k, (e, i, j)) <- zip [0 :: Int ..] es ]

    edgeLines e = concatMap (wrapText 32) (seLabel e)
    liftOf i j k | i == j    = 70 + 80 * k
                 | otherwise = 40 + 35 * abs (i - j) + 80 * k

    margin up = maximum (30 : [ liftOf i j k + 14 * length (edgeLines e) + 20
                              | (e, i, j, u, k) <- placed, u == up ])
    upM = margin True
    downM = margin False
    nodeTop = upM
    totalH  = upM + nodeH + downM

    defs = concat
      [ "<defs>"
      , marker "arr" "#666", marker "arrHot" "#2e5d50"
      , "</defs>" ]
    marker ident col = concat
      [ "<marker id='", ident, "' viewBox='0 0 10 10' refX='9' refY='5' "
      , "markerWidth='7' markerHeight='7' orient='auto'>"
      , "<path d='M0,0 L10,5 L0,10 z' fill='", col, "'/></marker>" ]

    drawNode (i, n) =
      let x     = leftX i
          isCur = cur == Just (snValue n)
          title = smVar m ++ " = " ++ show (snValue n)
                  ++ (if smInit m == Just (snValue n) then "  (start)" else "")
      in concat
        [ "<rect x='", show x, "' y='", show nodeTop, "' width='", show nodeW
        , "' height='", show nodeH, "' rx='8' fill='"
        , if isCur then "#d7ece4" else "#fff", "' stroke='"
        , if isCur then "#2e5d50" else "#888", "' stroke-width='"
        , if isCur then "3" else "1.5", "'/>"
        , txt (x + 10) (nodeTop + 20) "bold" "start" "#222" title
        , concat [ txt (x + 10) (nodeTop + 40 + 15 * k) "normal" "start" "#222" l
                 | (k, l) <- zip [0 ..] (nodeLines n) ] ]

    drawEdge (e, i, j, up, k) =
      let hot  = lastE == Just (seFrom e, seTo e)
          col  = if hot then "#2e5d50" else "#666"
          lift = liftOf i j k
          xi   = centerX i
          xj   = centerX j
          y0   = if up then nodeTop else nodeTop + nodeH
          cy   = if up then y0 - 2 * lift else y0 + 2 * lift
          ly   = if up then y0 - lift - 8 else y0 + lift + 16
          mx   = (xi + xj) `div` 2
          path | i == j    = concat ["M ", show (xi - 30), " ", show y0, " Q ", show xi
                                    , " ", show cy, " ", show (xi + 30), " ", show y0]
               | otherwise = concat ["M ", show xi, " ", show y0, " Q ", show mx
                                    , " ", show cy, " ", show xj, " ", show y0]
          ls = edgeLines e
          n  = length ls
          yy q = if up then ly - 14 * (n - 1 - q) else ly + 14 * q
      in concat
        [ "<path d='", path, "' fill='none' stroke='", col, "' stroke-width='"
        , if hot then "3" else "1.5", "' marker-end='url(#"
        , if hot then "arrHot" else "arr", ")'/>"
        , concat [ txt mx (yy q) "normal" "middle" col l | (q, l) <- zip [0 ..] ls ] ]

txt :: Int -> Int -> String -> String -> String -> String -> String
txt x y w anchor col s = concat
  [ "<text x='", show x, "' y='", show y, "' font-weight='", w
  , "' text-anchor='", anchor, "' fill='", col, "'>", esc s, "</text>" ]

wrapText :: Int -> String -> [String]
wrapText w = go "" . words
  where
    go cur [] = [cur | not (null cur)]
    go cur (x:xs)
      | null cur                          = go x xs
      | length cur + 1 + length x <= w    = go (cur ++ " " ++ x) xs
      | otherwise                         = cur : go x xs

esc :: String -> String
esc = concatMap f
  where f '<' = "&lt;"; f '>' = "&gt;"; f '&' = "&amp;"; f '\'' = "&#39;"; f c = [c]