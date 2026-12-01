module Main (main) where

import System.Environment (getArgs)

data Tree
  = Leaf
  | Node !Tree !Int !Int !Int !Tree

height :: Tree -> Int
height Leaf = 0
height (Node _ _ _ h _) = h

mkNode :: Tree -> Int -> Int -> Tree -> Tree
mkNode l k v r = Node l k v (1 + max (height l) (height r)) r

rotRight :: Tree -> Tree
rotRight (Node (Node ll xk xv _ lr) yk yv _ r) = mkNode ll xk xv (mkNode lr yk yv r)
rotRight t = t

rotLeft :: Tree -> Tree
rotLeft (Node l xk xv _ (Node rl yk yv _ rr)) = mkNode (mkNode l xk xv rl) yk yv rr
rotLeft t = t

balance :: Tree -> Int -> Int -> Tree -> Tree
balance l k v r
  | diff > 1 =
      case l of
        Node ll _ _ _ lr | height ll < height lr -> rotRight (mkNode (rotLeft l) k v r)
        _ -> rotRight (mkNode l k v r)
  | diff < -1 =
      case r of
        Node rl _ _ _ rr | height rr < height rl -> rotLeft (mkNode l k v (rotRight r))
        _ -> rotLeft (mkNode l k v r)
  | otherwise = mkNode l k v r
  where
    diff = height l - height r

insert :: Tree -> Int -> Int -> Tree
insert Leaf k v = Node Leaf k v 1 Leaf
insert (Node l tk tv _ r) k v
  | k < tk = balance (insert l k v) tk tv r
  | k > tk = balance l tk tv (insert r k v)
  | otherwise = mkNode l k v r

lookupTree :: Tree -> Int -> Int
lookupTree Leaf _ = 0
lookupTree (Node l tk tv _ r) k
  | k < tk = lookupTree l k
  | k > tk = lookupTree r k
  | otherwise = tv

buildLoop :: Int -> Int -> Tree -> Tree
buildLoop !i !limit !t
  | i > limit = t
  | otherwise =
      let key = rem (i * 40503 + 17) 16384
       in buildLoop (i + 1) limit (insert t key i)

queryLoop :: Int -> Int -> Tree -> Int -> Int
queryLoop !j !limit !t !acc
  | j > limit = acc
  | otherwise =
      let key
            | rem j 2 == 0 = rem ((quot j 2 + 1) * 40503 + 17) 16384
            | otherwise = rem (j * 25165 + 7) 16384
       in queryLoop (j + 1) limit t (acc + lookupTree t key)

main :: IO ()
main = do
  args <- getArgs
  case args of
    (raw : _) ->
      let n = read raw
          tree = buildLoop 1 n Leaf
       in print (queryLoop 1 n tree 0)
    [] -> error "missing N"
