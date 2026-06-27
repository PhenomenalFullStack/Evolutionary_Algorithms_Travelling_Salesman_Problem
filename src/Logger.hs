module Logger where

import Types

-- print a welcome message when the program starts
logBanner :: IO ()
logBanner = do
    putStrLn "=========================================="
    putStrLn "   TSP Evolutionary Algorithm - Haskell   "
    putStrLn "          Jabez Phala 220003367           "
    putStrLn "=========================================="
    putStrLn ""

-- print the status of a specific generation
logGeneration :: Int        -- which generation we are on
              -> Individual -- the best individual in this generation
              -> IO ()
logGeneration genNum ind =
    putStrLn $  "Gen "
             ++ padLeft 4 (show genNum)      
             ++ " | Best distance: "
             ++ show (fitness ind)

-- print the final best tour at the end of the algorithm
logResult :: Individual -> IO ()
logResult ind = do
    putStrLn ""
    putStrLn "=========================================="
    putStrLn "              FINAL RESULT                "
    putStrLn "=========================================="
    putStrLn $ "Best tour distance : " ++ show (fitness ind)
    putStrLn $ "Best tour route    : " ++ show (indTour ind)
    putStrLn "=========================================="
    putStrLn ""

padLeft :: Int -> String -> String
padLeft width s =
    let padding = width - length s      -- how many spaces we need to add
    in  replicate (max 0 padding) ' ' ++ s
