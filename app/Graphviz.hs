module Graphviz (digraph) where

import Control.Applicative (asum)

bfs :: (Eq a) => (a -> [a]) -> (a -> [a] -> b) -> a -> [b]
bfs g f v = b [v] []
  where
    b [] _ = []
    b (q : qs) vs
      | q `elem` vs = b qs vs
      | otherwise = f q desc : b (qs ++ desc) (q : vs)
      where
        desc = g q

quotedStr :: String -> String
quotedStr str = "\"" ++ f str ++ "\""
  where
    f ('\\' : cs) = "\\" ++ quotedStr cs
    f ('"' : cs) = "\\\"" ++ quotedStr cs
    f s = s

digraph :: (Eq a) => (a -> String) -> Maybe Int -> (a -> [a]) -> a -> String
digraph nodeLabel maxNodes g entry = "digraph {" ++ darkTheme ++ gvGraph ++ "}"
  where
    graph = case maxNodes of
      Just cnt -> take cnt full
      Nothing -> full
      where
        full = bfs g (,) entry

    gvGraph = unwords $ map gvNode' graph

    gvNode' (n, desc) =
      nodeID
        ++ "[shape=\"record\",label="
        ++ nodeID
        ++ "]; "
        ++ unwords (map nodeArrow desc)
      where
        nodeID = quotedStr $ nodeLabel n
        nodeArrow to = nodeID ++ " -> " ++ quotedStr (nodeLabel to) ++ ";"

    -- https://cprimozic.net/notes/posts/basic-graphviz-dark-theme-config
    darkTheme =
      asum
        [ "bgcolor=\"#181818\";",
          "node [",
          " label=\"...\"",
          " fontcolor = \"#e6e6e6\",",
          " style = filled,",
          " color = \"#e6e6e6\",",
          " fillcolor = \"#333333\"",
          "]\n",
          " edge [",
          " color = \"#e6e6e6\",",
          " fontcolor = \"#e6e6e6\"",
          "]\n"
        ]
