module Fitness where

import Types


-- euclidean distance
euclideanDistance :: City -> City -> Double
euclideanDistance c1 c2 =
    let dx = cityX c2 - cityX c1  
        dy = cityY c2 - cityY c1   
    in  sqrt (dx * dx + dy * dy)   


-- the total distance of travelling the entire tour
tourDistance :: [City]  
             -> Tour    
             -> Double  

tourDistance cities tourIndices =
    let n = length tourIndices
        -- get the city at position i in the tour
        -- city number at step i and actual City (with x,y coords)
        cityAt i = cities !! (tourIndices !! i)

        -- calculate the distance from city at position i to the NEXT city
        segmentDist i = euclideanDistance (cityAt i) (cityAt ((i + 1) `mod` n))

        -- map applies segmentDist to every number in that list
        allDistances = map segmentDist [0..n-1]

    in  sum allDistances  -- add up all the distances


-- Create an Individual by calculating its fitness from a Tour
evaluateIndividual :: [City] -> Tour -> Individual
evaluateIndividual cities t = Individual
    { indTour    = t                        -- store the tour as-is
    , fitness = tourDistance cities t       -- calculate total distance
    }

-- Turn a list of Tours into a list of Individuals (with fitness scores)
-- applies evaluateIndividual to every tour in the list
evaluatePopulation :: [City] -> [Tour] -> Population
evaluatePopulation cities tours = map (evaluateIndividual cities) tours