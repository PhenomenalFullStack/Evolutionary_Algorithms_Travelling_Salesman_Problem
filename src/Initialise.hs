module Initialise where

import Types
import Fitness
import System.Random


-- FISHER-YATES SHUFFLE
-- randomly reorder a list
-- This gives us a random permutation (a random tour)
--
-- Algorithm:
-- 1. Pick a random element from the list
-- 2. Put it at the front
-- 3. Recursively shuffle the remaining elements

fisherYatesShuffle :: [a] -> StdGen -> ([a], StdGen)
fisherYatesShuffle [] gen = ([], gen)

fisherYatesShuffle xs gen =
    let n = length xs
        -- Pick a random index from 0 to n-1
        (idx, gen') = randomR (0, n - 1) gen
        -- Get the element at that index
        chosen = xs !! idx
        -- Remove the chosen element from the list
        -- 'take idx xs' = elements before idx
        -- 'drop (idx+1) xs' = elements after idx
        remaining = take idx xs ++ drop (idx + 1) xs
        -- Shuffle the remaining elements recursively
        (shuffledRest, gen'') = fisherYatesShuffle remaining gen'
    in  (chosen : shuffledRest, gen'')


-- create one random route through all n cities
generateRandomTour :: Int             -- n: number of cities
                   -> StdGen          
                   -> (Tour, StdGen)  -- a random tour and updated generator
generateRandomTour n gen =

    -- shuffle this list to get a random ordering
    fisherYatesShuffle [0..n - 1] gen


-- Create multiple random tours one at a time
generateNTours :: Int               -- how many tours to generate
               -> Int               -- number of cities in each tour
               -> StdGen            -- random generator
               -> ([Tour], StdGen)  -- list of random tours and updated generator
generateNTours 0 _ gen = ([], gen)

generateNTours count cityCount gen =
    let (oneTour, gen')   = generateRandomTour cityCount gen
        (moreTours, gen'') = generateNTours (count - 1) cityCount gen'
    in  (oneTour : moreTours, gen'')



-- generate the full starting population of evaluated individuals
initialPopulation :: GeneticConfig        -- algorithm settings
                  -> [City]               -- the city map
                  -> StdGen               -- random generator
                  -> (Population, StdGen) -- the starting population and updated generator
initialPopulation config cities gen =
    let n       = length cities              -- number of cities
        popSize = populationSize config      -- how many individuals we want
        -- Generate popSize random tours
        (tours, gen') = generateNTours popSize n gen
        -- Evaluate each tour to create Individuals with fitness scores
        population = evaluatePopulation cities tours
    in  (population, gen')