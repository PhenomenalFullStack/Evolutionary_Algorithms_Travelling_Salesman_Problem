-- a custom data type that wraps a computation result together
-- with a log of messages describing what happened.
module EAResult where


data EAResult a = EAResult
    { eaValue :: a          -- the result value
    , eaLog   :: [String]   -- the accumulated log messages
    }


-- print an EAResult to the screen with show
instance Show a => Show (EAResult a) where
    -- 'show' converts the EAResult into a human-readable String
    show r =
        "EAResult\n"
        ++ "  Value : " ++ show (eaValue r) ++ "\n"
        ++ "  Log   :\n"
        ++ unlines (map ("    - " ++) (eaLog r))


instance Functor EAResult where
    fmap f result = EAResult
        { eaValue = f (eaValue result)
        , eaLog   = eaLog result
        }


-- APPLICATIVE INSTANCE
-- Applicative gives us two operations:
instance Applicative EAResult where
    -- pure: wrap any value with an empty log
    pure x = EAResult
        { eaValue = x
        , eaLog   = []   
        }

    -- (<*>): apply a wrapped function to a wrapped value
    -- resultF holds the function, resultX holds the value
    resultF <*> resultX = EAResult
        { eaValue = eaValue resultF (eaValue resultX)
        , eaLog   = eaLog resultF ++ eaLog resultX
        }


-- MONAD INSTANCE
-- Monad gives us (>>=) pronounced "bind".
-- It lets us CHAIN computations where each step can:
--   1. Read the result of the previous step
--   2. Add new log messages
--   3. Produce a new result
instance Monad EAResult where
    -- return is the same as pure: wrap a value with empty log
    return = pure

    result >>= f =
        let next = f (eaValue result)
        in  EAResult
                { eaValue = eaValue next
                -- The final value comes from 'next'
                , eaLog   = eaLog result ++ eaLog next
                -- The final log = old log THEN new log
                -- This is how messages accumulate across steps
                }

-- wrap a value with a single log message
resultWith :: String -> a -> EAResult a
resultWith msg val = EAResult
    { eaValue = val
    , eaLog   = [msg]   -- a list with one message
    }

-- wrap a value with no log message (same as pure)
resultPure :: a -> EAResult a
resultPure = pure

-- add a log message to an existing EAResult without changing the value
logMessage :: String -> EAResult ()
logMessage msg = EAResult
    { eaValue = ()     
    , eaLog   = [msg]   
    }


-- convert a distance to a "score" (lower is better so we invert)
-- distanceToScore takes a distance and returns 1/distance
-- fmap applies this transformation inside the EAResult box.
distanceToScore :: EAResult Double -> EAResult Double
distanceToScore r = fmap (\d -> if d == 0 then 0 else 1.0 / d) r
-- (\d -> ...) is an anonymous function: given distance d, return 1/d
-- fmap applies it to whatever is inside r without unwrapping manually

-- Round a distance result to 2 decimal places using fmap
roundResult :: EAResult Double -> EAResult Double
roundResult = fmap round2dp
  where
    round2dp d = fromIntegral (round (d * 100) :: Int) / 100.0

-- applicative to combine them: each can carry its own log.
improvementPercent :: EAResult Double   -- initial distance
                   -> EAResult Double   -- final distance
                   -> EAResult Double   -- percentage improvement
improvementPercent initR finalR =
    pure mkPct <*> initR <*> finalR
  where
    mkPct initial final =
        if initial == 0
        then 0
        else (initial - final) / initial * 100.0
    -- calculate percentage reduction in distance

-- MONAD EXAMPLE 
analyseGeneration :: Double   -- initial (random) best distance
                  -> Double   -- EA optimised best distance
                  -> Int      -- number of generations run
                  -> EAResult String   -- final analysis with full log
analyseGeneration initDist finalDist gens = do
    logMessage ("Initial distance   : " ++ show initDist)
    logMessage ("Optimised distance : " ++ show finalDist)
    let improvement = (initDist - finalDist) / initDist * 100.0
    logMessage ("Improvement        : " ++ show (round2 improvement) ++ "%")
    let perGen = (initDist - finalDist) / fromIntegral gens
    logMessage ("Avg gain per gen   : " ++ show (round2 perGen))
    let verdict
          | improvement >= 40 = "Excellent — strong convergence"
          | improvement >= 20 = "Good — meaningful improvement"
          | improvement >= 5  = "Moderate — some improvement"
          | otherwise         = "Weak — consider tuning parameters"
    logMessage ("Verdict            : " ++ verdict)
    return verdict
  where
    round2 d = fromIntegral (round (d * 100) :: Int) / 100.0 :: Double
    -- helper: round to 2 decimal places for display

-- run analyseGeneration and print results.
-- the IO action that Main.hs will call.
runAnalysis :: Double -> Double -> Int -> IO ()
runAnalysis initDist finalDist gens = do
    putStrLn ""
    putStrLn "=========================================="
    putStrLn "  EA RESULT ANALYSIS (Functor/Applicative/Monad)"
    putStrLn "=========================================="

    let analysis = analyseGeneration initDist finalDist gens

    putStrLn "Computation log:"
    mapM_ (\msg -> putStrLn ("  " ++ msg)) (eaLog analysis)

    -- print the final verdict value
    putStrLn ""
    putStrLn ("Final verdict: " ++ eaValue analysis)

    -- demonstrate fmap: transform the distance using Functor
    let initResult  = resultWith "Initial distance loaded" initDist
    let scoreResult = distanceToScore initResult
    putStrLn ""
    putStrLn "Functor demo (fmap distanceToScore):"
    putStrLn ("  Input value : " ++ show (eaValue initResult))
    putStrLn ("  Output value: " ++ show (eaValue scoreResult))
    putStrLn ("  Log         : " ++ show (eaLog  scoreResult))

    -- demonstrate Applicative: combine two results
    let finalResult = resultWith "Final distance loaded" finalDist
    let pctResult   = improvementPercent initResult finalResult
    putStrLn ""
    putStrLn "Applicative demo (pure f <*> x <*> y):"
    putStrLn ("  Improvement : " ++ show (eaValue pctResult) ++ "%")
    putStrLn ("  Combined log: " ++ show (eaLog pctResult))

    putStrLn "=========================================="