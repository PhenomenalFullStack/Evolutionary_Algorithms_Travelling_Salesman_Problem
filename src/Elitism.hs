module Elitism where

import Types
import Data.List  (minimumBy, maximumBy)
import Data.Ord   (comparing)


-- the best individual from the old population survives into the new one
-- if the new population's best is already better, we leave it alone
applyElitism :: Population   -- the OLD population (previous generation)
             -> Population   -- the NEW population (just produced)
             -> Population   -- the result: new population with elitism applied
applyElitism oldPop newPop =
    let 
        bestOld  = minimumBy (comparing fitness) oldPop

        bestNew  = minimumBy (comparing fitness) newPop

    in  if fitness bestOld < fitness bestNew
        then
            let worstNew = maximumBy (comparing fitness) newPop
            in  replaceFirst worstNew bestOld newPop
        else
            newPop


-- find the first individual in the population that matches 'target'
-- and replace it with 'replacement'
replaceFirst :: Individual   -- the individual to remove (the worst)
             -> Individual   -- the individual to insert (the best old)
             -> Population   -- the population to modify
             -> Population   -- the modified population
replaceFirst _ _ [] = []

replaceFirst target replacement (x : xs)
    | fitness x == fitness target = replacement : xs
    | otherwise                   = x : replaceFirst target replacement xs