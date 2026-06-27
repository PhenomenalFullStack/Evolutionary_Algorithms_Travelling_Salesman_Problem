module Parser where

import Types
import Text.Read (readMaybe)

-- convert the text content of a CSV file into a list of Cities
parseCities :: String -> Either String [City]
parseCities content =
    let 
        allLines  = lines content
        nonEmpty  = filter (not . null) allLines
        dataLines = filter (not . isHeader) nonEmpty
        results   = map parseLine dataLines
    in  
        sequence results

isHeader :: String -> Bool
isHeader []      = True        
isHeader (c : _) = c `elem` (['a'..'z'] ++ ['A'..'Z'] ++ "\"")

-- convert one CSV line into a City
parseLine :: String -> Either String City
parseLine line =
    let parts = splitOn ',' line     
    in  case parts of
            [xStr, yStr]        -> parseXY xStr yStr
            [_, xStr, yStr]     -> parseXY xStr yStr
            _                   ->
                Left ("Could not understand line: " ++ line)

-- parse two strings as x and y coordinates into a City
parseXY :: String -> String -> Either String City
parseXY xStr yStr =
    case (readMaybe (trim xStr), readMaybe (trim yStr)) of
        (Just x, Just y) -> Right (City { cityX = x, cityY = y })
        -- Both parsed successfully: return the City
        _                ->
            Left ("Could not read numbers from: " ++ xStr ++ ", " ++ yStr)


-- split a string into parts wherever a delimiter character appears
splitOn :: Char -> String -> [String]
splitOn _ "" = [""]

splitOn delim (c : cs)
    | c == delim = "" : splitOn delim cs
    | otherwise =
        case splitOn delim cs of
            []                    -> [[c]]
            (firstPart : restParts) -> (c : firstPart) : restParts


-- remove leading and trailing spaces from a string
trim :: String -> String
trim = reverse . dropWhile (== ' ') . reverse . dropWhile (== ' ')

-- read a file from disk and parse it into cities
loadCities :: FilePath -> IO (Either String [City])
loadCities path = do
    content <- readFile path         -- read the entire file as a String
    return (parseCities content)     -- parse and return the result