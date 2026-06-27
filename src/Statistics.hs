-- computes useful statistics about the population at any point
-- during the evolution.
-- This class shows the usesage of Functor, Applicative and Monads
module Statistics where

import Types

import Data.List   (minimumBy, maximumBy, sort)
import Data.Ord    (comparing)

import Control.Applicative (liftA2)

data PopStats = PopStats
    { statBest    :: Double   -- shortest (best) distance in population
    , statWorst   :: Double   -- longest (worst) distance in population
    , statAverage :: Double   -- average distance across population
    , statMedian  :: Double   -- middle distance value
    , statRange   :: Double   -- difference between worst and best
    , statSize    :: Int      -- how many individuals in population
    } deriving (Show)


-- functor application

-- extract all fitness values from a population using fmap.
-- population is [Individual], fmap applies 'fitness' to each.
allFitnesses :: Population -> [Double]
allFitnesses pop = fmap fitness pop


-- extract all tour lengths (number of cities) 
allTourLengths :: Population -> [Int]
allTourLengths pop = fmap (length . indTour) pop


-- safe average: returns Nothing if the population is empty
safeAverage :: Population -> Maybe Double
safeAverage [] = Nothing
-- Base case: empty population has no average
safeAverage pop = do
    --  get all fitness values using our Functor function
    let fs = allFitnesses pop

    -- get the count. 'Just' wraps it in Maybe.
    let n = fromIntegral (length fs) :: Double

    -- compute the sum. Again, sum never fails.
    let total = sum fs

    -- safely divide. Check for n == 0 just in case.
    if n == 0
        then Nothing
        else return (total / n)

-- safe median: sort all fitness values and pick the middle one
safeMedian :: Population -> Maybe Double
safeMedian [] = Nothing
safeMedian pop = do
    let fs     = sort (allFitnesses pop)
    let n      = length fs
    let midIdx = n `div` 2

    if null fs
        then Nothing
        else return (fs !! midIdx)

-- safe range: worst fitness minus best fitness
safeRange :: Population -> Maybe Double
safeRange [] = Nothing
safeRange pop = do
    let fs = allFitnesses pop
    minVal <- safeMin fs
    maxVal <- safeMax fs
    return (maxVal - minVal)

-- safely get minimum of a list
safeMin :: [Double] -> Maybe Double
safeMin [] = Nothing              -- empty list has no minimum
safeMin xs = Just (minimum xs)   -- non-empty: minimum is safe

-- safely get maximum of a list
safeMax :: [Double] -> Maybe Double
safeMax [] = Nothing
safeMax xs = Just (maximum xs)


-- applicative
-- compute the improvement ratio between two populations.
-- uses liftA2 to combine two Maybe Double values.
-- returns Nothing if either population is empty.
improvementRatio :: Population   -- old population (worse)
                 -> Population   -- new population (better)
                 -> Maybe Double  -- ratio of improvement, or Nothing
improvementRatio oldPop newPop =
    let oldBest = safeBestFitness oldPop
        newBest = safeBestFitness newPop

        -- calcRatio :: Double -> Double -> Double
        calcRatio old new
            | old == 0  = 0          -- avoid division by zero
            | otherwise = (old - new) / old * 100.0
        
    in  liftA2 calcRatio oldBest newBest

-- safe best fitness: the minimum fitness in the population
safeBestFitness :: Population -> Maybe Double
safeBestFitness [] = Nothing
safeBestFitness pop =
    Just (fitness (minimumBy (comparing fitness) pop))

-- safe worst fitness: the maximum fitness in the population
safeWorstFitness :: Population -> Maybe Double
safeWorstFitness [] = Nothing
safeWorstFitness pop =
    Just (fitness (maximumBy (comparing fitness) pop))

-- Compute both best and worst together using Applicative
-- Returns a pair (best, worst) or Nothing if population is empty
bestAndWorst :: Population -> Maybe (Double, Double)
bestAndWorst pop =
    liftA2 (,) (safeBestFitness pop) (safeWorstFitness pop)


-- combines all the above functions into one PopStats record.
-- uses the Maybe monad to chain all computations safely.
computeStats :: Population -> Maybe PopStats
computeStats [] = Nothing
computeStats pop = do

    avg    <- safeAverage pop
    median <- safeMedian pop
    range  <- safeRange pop
    (best, worst) <- bestAndWorst pop
    let sz = length pop
    return PopStats
        { statBest    = best
        , statWorst   = worst
        , statAverage = avg
        , statMedian  = median
        , statRange   = range
        , statSize    = sz
        }

-- Monads
-- the monad chain below checks if the population has converged
-- hasConverged: True if the range of fitness values is below threshold
hasConverged :: Population   -- the current population
             -> Double       -- threshold: if range < this, converged
             -> Maybe Bool   -- Nothing if population is empty
hasConverged pop threshold = do
    r <- safeRange pop
    -- safeRange gives Maybe Double; <- extracts it or propagates Nothing
    return (r < threshold)
    -- 'return' wraps the Bool result in Just

-- diversityScore: how spread out the population is
diversityScore :: Population -> Maybe Double
diversityScore [] = Nothing
diversityScore pop = do
    best  <- safeBestFitness pop
    worst <- safeWorstFitness pop
    avg   <- safeAverage pop
    -- If avg is 0, diversity is 0 (pathological case)
    if avg == 0
        then return 0.0
        else return ((worst - best) / avg)


-- print the stats
-- An IO action that computes and prints stats for a population.
printStats :: String -> Population -> IO ()
printStats label pop = do
    putStrLn ""
    putStrLn ("--- Statistics: " ++ label ++ " ---")
    case computeStats pop of
        Nothing ->
            putStrLn "  (population is empty — no statistics available)"
        Just stats -> do
            putStrLn ("  Size    : " ++ show (statSize    stats))
            putStrLn ("  Best    : " ++ fmt  (statBest    stats))
            putStrLn ("  Worst   : " ++ fmt  (statWorst   stats))
            putStrLn ("  Average : " ++ fmt  (statAverage stats))
            putStrLn ("  Median  : " ++ fmt  (statMedian  stats))
            putStrLn ("  Range   : " ++ fmt  (statRange   stats))

            -- convergence check using the Maybe monad result
            case hasConverged pop 50.0 of
                Just True  -> putStrLn "  Status  : CONVERGED (range < 50)"
                Just False -> putStrLn "  Status  : Still evolving (range >= 50)"
                Nothing    -> putStrLn "  Status  : Unknown"

            -- diversity score
            case diversityScore pop of
                Just d  -> putStrLn ("  Diversity: " ++ fmt d)
                Nothing -> putStrLn "  Diversity: N/A"
  where
    fmt d = show (fromIntegral (round (d * 100) :: Int) / 100.0 :: Double)
    -- format a Double to 2 decimal places


-- Applicative - to safely compare two populations
-- and prints a summary of how much improved.
compareGenerations :: Population   -- initial (random) population
                   -> Population   -- final (evolved) population
                   -> IO ()
compareGenerations initPop finalPop = do
    putStrLn "--- Generation Comparison (Applicative: liftA2) ---"

    -- combines two Maybe Double values using a function
    let ratio = improvementRatio initPop finalPop
    case ratio of
        Nothing ->
            putStrLn "  Could not compute improvement (empty population?)"
        Just pct ->
            putStrLn ("  Best distance improved by: "
                      ++ show (fromIntegral (round (pct * 100) :: Int)
                                / 100.0 :: Double)
                      ++ "%")

    -- show best distances from each using fmap on Maybe
    let initBest  = fmap show (safeBestFitness initPop)
    let finalBest = fmap show (safeBestFitness finalPop)

    putStrLn ("  Initial best : " ++ maybe "N/A" id initBest)
    putStrLn ("  Final best   : " ++ maybe "N/A" id finalBest)
