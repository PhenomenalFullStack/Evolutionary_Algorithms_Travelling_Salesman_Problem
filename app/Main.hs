module Main where

import Types
import Parser
import Initialise
import Evolution
import Logger
import Visualisation     -- our new visualisation module
import EAResult      --  our custom Functor/Applicative/Monad type
import Statistics    -- population statistics module

import System.Random  (getStdGen)
import System.Exit    (exitFailure)
import Data.List      (minimumBy)
import Data.Ord       (comparing)

main :: IO ()
main = do
    -- Step 1: Welcome banner
    logBanner

    -- Step 2: Load cities from CSV
    putStrLn "Loading city data from: data/cities.csv"
    result <- loadCities "data/cities.csv"

    cities <- case result of
        Left errMsg -> do
            putStrLn ("ERROR: " ++ errMsg)
            exitFailure
        Right cs -> do
            putStrLn ("Successfully loaded " ++ show (length cs) ++ " cities.")
            return cs

    -- Step 3: Configuration
    let config = defaultConfig

    putStrLn ""
    putStrLn "Algorithm Configuration:"
    putStrLn ("  Population size : " ++ show (populationSize config))
    putStrLn ("  Generations     : " ++ show (numGenerations config))
    putStrLn ("  Mutation rate   : " ++ show (mutationRate config))
    putStrLn ("  Tournament size : " ++ show (tournamentSize config))
    putStrLn ""

    -- Step 4: Seed the random generator
    gen <- getStdGen

    -- Step 5: Build the initial population
    let (initialPop, gen') = initialPopulation config cities gen

    -- Step 6: Record the BEST tour in the initial (random) population
    -- We save this so we can show it in the "before" picture
    let initBestIndividual = minimumBy (comparing fitness) initialPop
    let initBestTour       = indTour initBestIndividual
    let initBestDist       = fitness initBestIndividual

    putStrLn ("Initial best distance (random): " ++ show initBestDist)
    putStrLn ""
    putStrLn "Starting evolution..."
    putStrLn ""

    -- Step 7: Run the EA
    bestIndividual <- runEvolution
        1
        (numGenerations config)
        initialPop
        config
        cities
        gen'

    -- Step 8: Print final result to console
    logResult bestIndividual

    -- NEW: print statistics for the FINAL population
    -- We rebuild the final population from the best individual
    -- (Statistics works on any Population)
    let finalDist = fitness bestIndividual

    -- NEW: compare initial vs final using Applicative (liftA2)
    compareGenerations initialPop [bestIndividual]

    -- NEW: run full monadic analysis using EAResult
    -- Shows Functor, Applicative, and Monad in action
    runAnalysis initBestDist finalDist (numGenerations config)

    putStrLn "Opening visualisation window..."
    putStrLn "(Close the window to exit the program)"
    showComparison
        cities
        initBestTour
        (indTour bestIndividual)
        initBestDist
        finalDist