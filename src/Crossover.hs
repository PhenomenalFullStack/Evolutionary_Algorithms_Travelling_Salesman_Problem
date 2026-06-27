module Crossover where

import Types
import System.Random


-- given two parent tours, produce one child tour
orderCrossover :: Tour              -- parent 1
               -> Tour              -- parent 2
               -> StdGen            -- random generator in
               -> (Tour, StdGen)    -- child tour and updated generator out
  
orderCrossover parent1 parent2 gen =
    let n = length parent1

        -- pick two random cut point positions in the tour
        (i, gen')  = randomR (0, n - 1) gen    -- first cut point
        (j, gen'') = randomR (0, n - 1) gen'   -- second cut point

        -- make sure start is the smaller of the two
        start = min i j
        end   = max i j

        -- extract the segment from parent1 (from position start to end, inclusive)
        segment = slice start (end + 1) parent1

        -- from parent2, keep only cities NOT already in the segment
        remaining = filter (\city -> city `notElem` segment) parent2

        -- build the child tour:
        child =  take start remaining         -- cities before the segment
              ++ segment                      -- the segment itself
              ++ drop start remaining         -- cities after the segment

    in  (child, gen'')


-- get a portion of a list from index 'start' up to (but not including) 'end'
slice :: Int -> Int -> [a] -> [a]
slice start end xs = take (end - start) (drop start xs)
