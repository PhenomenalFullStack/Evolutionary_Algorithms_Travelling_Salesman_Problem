module Evolution where

import Types
import Fitness
import Selection
import Crossover
import Mutation
import Elitism
import Logger
import System.Random
import Data.List  (minimumBy)
import Data.Ord   (comparing)

-- select two parents, cross them over, maybe mutate the result
produceOffspring :: Population          -- the current population
                 -> GeneticConfig       -- algorithm settings
                 -> [City]              -- the city map (for fitness evaluation)
                 -> StdGen              -- random generator in
                 -> (Individual, StdGen) -- the new individual and updated generator
produceOffspring pop config cities gen =
    let k    = tournamentSize config    
        rate = mutationRate config      -- mutation probability

        (parent1, gen1) = tournamentSelect pop k gen

        (parent2, gen2) = tournamentSelect pop k gen1

        (childTour, gen3) = orderCrossover (indTour parent1) (indTour parent2) gen2

        (mutatedTour, gen4) = conditionalMutate rate childTour gen3

        child = evaluateIndividual cities mutatedTour

    in  (child, gen4)

-- repeatedly call produceOffspring to fill a new population
produceNOffspring :: Int               -- how many offspring to produce
                  -> Population        -- the current population (for selection)
                  -> GeneticConfig
                  -> [City]
                  -> StdGen
                  -> (Population, StdGen)
produceNOffspring 0 _ _ _ gen = ([], gen)

produceNOffspring n pop config cities gen =
    let (one,  gen')  = produceOffspring pop config cities gen
        (rest, gen'') = produceNOffspring (n - 1) pop config cities gen'
    in  (one : rest, gen'')

-- produce a full new population, then apply elitism
evolveOneGeneration :: Population          -- current generation's population
                    -> GeneticConfig
                    -> [City]
                    -> StdGen
                    -> (Population, StdGen) -- next generation's population
evolveOneGeneration pop config cities gen =
    let n = populationSize config
        -- Produce n new offspring using the current population as parents
        (newPop, gen') = produceNOffspring n pop config cities gen
        -- Apply elitism: ensure the best from the old generation survives
        finalPop = applyElitism pop newPop
    in  (finalPop, gen')

-- runs for 'totalGens' generations and returns the best Individual found
runEvolution :: Int          -- current generation number (starts at 1)
             -> Int          -- total number of generations to run
             -> Population   -- the current population
             -> GeneticConfig
             -> [City]
             -> StdGen
             -> IO Individual -- IO because we print logs to screen
runEvolution currentGen totalGens pop config cities gen
    | currentGen > totalGens =
        let best = minimumBy (comparing fitness) pop
        in  return best     -- 'return' wraps a pure value into IO

    -- RECURSIVE CASE: evolve one more generation
    | otherwise = do
        -- evolve the population by one generation
        let (newPop, gen') = evolveOneGeneration pop config cities gen

        -- find the best individual in the new population
        let best = minimumBy (comparing fitness) newPop

        -- log progress every 50 generations so we can see the algorithm working
        if currentGen `mod` 50 == 0 || currentGen == 1
            then logGeneration currentGen best
            else return ()   -- "do nothing" IO action

        -- recurse: evolve the next generation
        runEvolution (currentGen + 1) totalGens newPop config cities gen'