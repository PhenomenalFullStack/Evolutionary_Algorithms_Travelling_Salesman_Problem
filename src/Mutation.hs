module Mutation where

import Types
import System.Random


-- pick two random positions in the tour and swap the cities there
-- this makes a small random change to the route
swapMutate :: Tour            -- the tour to mutate
           -> StdGen          -- random generator in
           -> (Tour, StdGen)  -- mutated tour and updated generator out
swapMutate t gen =
    let n = length t
        -- Pick two different random positions
        (i, gen')  = randomR (0, n - 1) gen    -- first position
        (j, gen'') = randomR (0, n - 1) gen'   -- second position
        -- Swap the elements at positions i and j
        mutated = swapAt i j t
    in  (mutated, gen'')


-- Replace the elements at positions i and j in a list with each other
swapAt :: Int -> Int -> [a] -> [a]
swapAt i j xs =
    let elemI = xs !! i   -- the value currently at position i
        elemJ = xs !! j   -- the value currently at position j
        -- 'zipWith' pairs each element with its index, then applies a function
        -- We use [0..] to generate the index list (0, 1, 2, ...)
        replace idx x
            | idx == i  = elemJ   -- at position i, put what was at j
            | idx == j  = elemI   -- at position j, put what was at i
            | otherwise = x       -- everywhere else, keep the original
    in  zipWith replace [0..] xs


-- Only mutate if a random number is below the mutation rate
-- This gives us probabilistic mutation
conditionalMutate :: Double           -- mutation rate (e.g. 0.05 = 5% chance)
                  -> Tour             -- the tour to possibly mutate
                  -> StdGen           
                  -> (Tour, StdGen)   -- (possibly mutated) tour and updated generator

conditionalMutate rate t gen =
    let (r, gen') = randomR (0.0 :: Double, 1.0) gen
    -- r is a random decimal between 0.0 and 1.0
    in  if r < rate
        then swapMutate t gen'   -- mutate if random number is below the rate
        else (t, gen')           -- otherwise return the tour unchanged