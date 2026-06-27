-- data structures
module Types where

-- a city is a point on a 2D map with an x and y coordinate
data City = City
    { cityX :: Double   
    , cityY :: Double   
    } deriving (Show, Eq)

-- a tour is a route: an ordered list of city numbers
type Tour = [Int]

-- one candidate solution in our population
-- stores both the route (tour) and how good the route is (fitness)
data Individual = Individual
    { indTour    :: Tour    -- the route this individual takes
    , fitness :: Double     -- total distance of the route (LOWER = BETTER)
    } deriving (Show, Eq)

-- entire group of candidate solutions we evolve
type Population = [Individual]

-- the settings that control how the algorithm runs
data GeneticConfig = GeneticConfig
    { populationSize :: Int     -- how many individuals are in the population
    , mutationRate   :: Double  -- probability of mutating a tour 
    , crossoverRate  :: Double  -- probability of crossing over two parents 
    , numGenerations :: Int     -- how many generations to run the algorithm for
    , tournamentSize :: Int     -- how many individuals compete in each tournament
    } deriving (Show)

-- parameters
defaultConfig :: GeneticConfig
defaultConfig = GeneticConfig
    { populationSize = 100    -- 100 individuals competing each generation
    , mutationRate   = 0.05   -- 5% chance that a tour gets mutated
    , crossoverRate  = 0.8    -- 80% chance that crossover happens
    , numGenerations = 5000   -- run for 500 generations
    , tournamentSize = 5      -- 5 individuals compete in each tournament
    }