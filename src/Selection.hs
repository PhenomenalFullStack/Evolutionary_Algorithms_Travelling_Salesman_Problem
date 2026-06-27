module Selection where

import Types
import System.Random   
import Data.List       (minimumBy)   
import Data.Ord        (comparing)   


-- Randomly pick k individuals from the population
-- The one with the LOWEST fitness (shortest tour) wins
-- This winner becomes a parent for the next generation
-- This function returns BOTH the winner AND the updated random generator
tournamentSelect :: Population        -- the whole population to select from
                 -> Int               -- k: how many individuals compete
                 -> StdGen            -- random number generator (input)
                 -> (Individual, StdGen)  -- winner and updated generator (output)

tournamentSelect pop k gen =
    let n = length pop
        -- Pick k random positions in the population
        (indices, gen') = pickKIndices k n gen
        -- Get the actual individuals at those positions
        -- (pop !!) is a function that gets element at an index from pop
        competitors = map (pop !!) indices
        -- The best competitor is the one with the minimum fitness (distance)
        winner = minimumBy (comparing fitness) competitors
    in  (winner, gen')  -- return the winner and the updated generator

-- generate k random numbers between 0 and n-1
pickKIndices :: Int               
             -> Int               
             -> StdGen            -- random generator in
             -> ([Int], StdGen)   
pickKIndices 0 _ gen = ([], gen)

pickKIndices k n gen =
    let (idx,  gen')  = randomR (0, n - 1) gen     -- pick one random index
        (rest, gen'') = pickKIndices (k - 1) n gen' -- pick the remaining k-1 indices
    in  (idx : rest, gen'')
