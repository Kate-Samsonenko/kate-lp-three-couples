{-# LANGUAGE DeriveGeneric #-}

module JealousHusbands where

import Data.List (sort, subsequences)
import qualified Data.Set as Set
import qualified Data.Sequence as Seq
import Data.Sequence (Seq((:<|)), (|>))
import qualified Data.Map.Strict as Map

-- ----
-- Дані
-- ----

data Side = L | R
  deriving (Eq, Ord, Show)

data Person = H1 | H2 | H3 | W1 | W2 | W3
  deriving (Eq, Ord, Show, Enum, Bounded)

allPeople :: [Person]
allPeople = [minBound .. maxBound]

isHusband :: Person -> Bool
isHusband p = p `elem` [H1, H2, H3]

isWife :: Person -> Bool
isWife p = p `elem` [W1, W2, W3]

husbandOf :: Person -> Person
husbandOf W1 = H1
husbandOf W2 = H2
husbandOf W3 = H3
husbandOf _  = error "husbandOf: not a wife"

-- ----
-- Стан
-- ----

-- boat side + left bank people (right bank = complement)

data State = State
  { boat  :: Side
  , leftB :: [Person]
  , rightB :: [Person]
  }
  deriving (Eq, Ord, Show)

canon :: State -> State
canon (State b l r) = State b (sort l) (sort r)

initial :: State
initial = canon $ State L allPeople []

goal :: State
goal = canon $ State R [] allPeople

-- ----
-- Безпека
-- ----

safeBank :: [Person] -> Bool
safeBank bank =
  let men   = filter isHusband bank
      women = filter isWife bank
  in  null men
      || null women
      || not (any wifeInDanger women)
  where
    wifeInDanger w =
      let h = husbandOf w
          hPresent = h `elem` bank
          otherMenPresent = any (\m -> isHusband m && m /= h && m `elem` bank) bank
      in (not hPresent) && otherMenPresent

safeState :: State -> Bool
safeState (State _ l r) = safeBank l && safeBank r

-- ----
-- Генерація пасажирів 
-- ----

passengerChoices :: [Person] -> [[Person]]
passengerChoices bank =
  [ xs
  | xs <- subsequences bank
  , let k = length xs
  , k == 1 || k == 2
  ]

-- ----
-- Один крок
-- ----

removeAll :: Eq a => [a] -> [a] -> [a]
removeAll xs from = foldl (flip remove1) from xs
  where
    remove1 a lst = case break (== a) lst of
      (pref, _ : suf) -> pref ++ suf
      _               -> lst  -- не повинно статись

addAll :: [Person] -> [Person] -> [Person]
addAll xs bank = sort (xs ++ bank)

neighbors :: State -> [(State, [Person])]  -- (nextState, movePassengers)
neighbors s@(State b l r) =
  let (from, to, mkNext) = case b of
        L -> (l, r, \l' r' -> canon (State R l' r'))
        R -> (r, l, \r' l' -> canon (State L l' r'))
  in
    [ (next, ps)
    | ps <- passengerChoices from
    , let from' = removeAll ps from
    , let to'   = addAll ps to
    , let next  = case b of
                    L -> mkNext from' to'
                    R -> mkNext from' to'  -- тут from=right, to=left, mkNext вже враховує
    , safeState next
    ]

-- ----
-- BFS (Sequence як черга, Set visited)
-- + відновлення шляху через parent-map
-- ----

type Parent = Map.Map State (State, [Person])  -- child -> (parent, moveUsed)

bfsSolve :: State -> State -> Maybe ([(State, Maybe [Person])])
bfsSolve start target =
  reconstruct <$> go (Seq.singleton start) (Set.singleton start) Map.empty
  where
    go :: Seq State -> Set.Set State -> Parent -> Maybe Parent
    go q visited parent =
      case q of
        Seq.Empty -> Nothing
        (cur :<| rest)
          | cur == target -> Just parent
          | otherwise ->
              let nexts = [ (nxt, mv) | (nxt, mv) <- neighbors cur, Set.notMember nxt visited ]
                  visited' = foldr (Set.insert . fst) visited nexts
                  parent'  = foldr (\(nxt,mv) pm -> Map.insert nxt (cur,mv) pm) parent nexts
                  q'       = foldl (\acc (nxt,_) -> acc |> nxt) rest nexts
              in go q' visited' parent'

    reconstruct :: Parent -> [(State, Maybe [Person])]
    reconstruct parent =
      let build cur acc =
            if cur == start
              then (start, Nothing) : acc
              else case Map.lookup cur parent of
                     Nothing -> []  -- не має статись, якщо шлях знайдено
                     Just (p, mv) -> build p ((cur, Just mv) : acc)
      in build target []

-- ----
-- Друк 
-- ----

print :: [(State, Maybe [Person])] -> String
print path =
  unlines $ zipWith showStep [0 :: Int ..] path
  where
    showStep i (State b l r, mv) =
      "Step " ++ show i ++ ":\n"
      ++ "  boat:  " ++ show b ++ "\n"
      ++ "  left:  " ++ show l ++ "\n"
      ++ "  right: " ++ show r ++ "\n"
      ++ case mv of
           Nothing -> ""
           Just ps -> "  moved: " ++ show ps ++ "\n"

-- ----
-- Запуск
-- ----

solve :: IO ()
solve =
  case bfsSolve initial goal of
    Nothing   -> putStrLn "No solution."
    Just path -> putStrLn (pretty path)
