module Visualisation where

import Types
import System.IO   (hSetEncoding, stdout, utf8)


showComparison :: [City]    -- all cities
               -> Tour      -- initial random tour
               -> Tour      -- EA optimised tour
               -> Double    -- initial distance
               -> Double    -- optimised distance
               -> IO ()
showComparison cities initTour bestTour initDist bestDist = do
    hSetEncoding stdout utf8

    let outPath = "tour_comparison.html"
    let html = buildHtml cities initTour bestTour initDist bestDist
    writeFile outPath html

    putStrLn ("Visualisation saved to: " ++ outPath)
    putStrLn "Open that file in any web browser to see the route comparison."

buildHtml :: [City] -> Tour -> Tour -> Double -> Double -> String
buildHtml cities initTour bestTour initDist bestDist =
    let improvement = (initDist - bestDist) / initDist * 100.0

        leftSvg  = buildSvg cities initTour "#e05252" "Initial Random Tour"
        rightSvg = buildSvg cities bestTour "#52e07a" "EA Optimised Tour"

    in unlines
        [ "<!DOCTYPE html>"
        , "<html lang='en'>"
        , "<head>"
        , "  <meta charset='UTF-8'>"
        , "  <title>TSP EA - Route Comparison</title>"
        , "  <style>"
        , "    body {"
        , "      background: #9a4d00;"
        , "      color: #f0f0f0;"
        , "      font-family: 'Segoe UI', Arial, sans-serif;"
        , "      margin: 0; padding: 20px;"
        , "    }"
        , "    h1 {"
        , "      text-align: center;"
        , "      color: #f0f0f0;"
        , "      font-size: 1.4em;"
        , "      margin-bottom: 6px;"
        , "    }"
        , "    .subtitle {"
        , "      text-align: center;"
        , "      color: #e0dfdf;"
        , "      font-size: 0.9em;"
        , "      margin-bottom: 20px;"
        , "    }"
        , "    .panels {"
        , "      display: flex;"
        , "      gap: 20px;"
        , "      justify-content: center;"
        , "      flex-wrap: wrap;"
        , "    }"
        , "    .panel {"
        , "      background: #d17104;"
        , "      border-radius: 12px;"
        , "      padding: 16px;"
        , "      flex: 1;"
        , "      min-width: 340px;"
        , "      max-width: 520px;"
        , "    }"
        , "    .panel h2 {"
        , "      text-align: center;"
        , "      font-size: 1em;"
        , "      margin: 0 0 8px 0;"
        , "    }"
        , "    .panel-init h2 { color: #fc0000; }"
        , "    .panel-best h2 { color: #3ac200; }"
        , "    .dist {"
        , "      text-align: center;"
        , "      font-size: 0.85em;"
        , "      color: #cdcdcd;"
        , "      margin-bottom: 10px;"
        , "    }"
        , "    svg { width: 100%; height: auto; display: block; }"
        , "    .summary {"
        , "      text-align: center;"
        , "      margin-top: 22px;"
        , "      font-size: 1em;"
        , "      color: #3ac200;"
        , "      font-weight: bold;"
        , "    }"
        , "    .stats {"
        , "      display: flex;"
        , "      justify-content: center;"
        , "      gap: 40px;"
        , "      margin-top: 14px;"
        , "      flex-wrap: wrap;"
        , "    }"
        , "    .stat {"
        , "      text-align: center;"
        , "      background: #2e221a;"
        , "      padding: 10px 24px;"
        , "      border-radius: 8px;"
        , "    }"
        , "    .stat-label { font-size: 0.78em; color: #e0dfdf; }"
        , "    .stat-value { font-size: 1.2em; font-weight: bold; color: #d17104; }"
        , "  </style>"
        , "</head>"
        , "<body>"
        , "  <h1>TSP Evolutionary Algorithm - Route Visualisation</h1>"
        , "  <div class='subtitle'>"
        , "    Jabez Phala &nbsp;|&nbsp; Student Number: 220003367"
        , "    &nbsp;|&nbsp; Module: IT18X17"
        , "  </div>"
        , ""
        , "  <div class='panels'>"
        , ""
        , "    <div class='panel panel-init'>"
        , "      <h2>&#9679; Initial Random Tour</h2>"
        , "      <div class='dist'>Distance: " ++ fmt2 initDist ++ "</div>"
        ,          leftSvg
        , "    </div>"
        , ""
        , "    <div class='panel panel-best'>"
        , "      <h2>&#9679; EA Optimised Tour</h2>"
        , "      <div class='dist'>Distance: " ++ fmt2 bestDist ++ "</div>"
        ,          rightSvg
        , "    </div>"
        , ""
        , "  </div>"
        , ""
        , "  <div class='stats'>"
        , "    <div class='stat'>"
        , "      <div class='stat-label'>Initial Distance</div>"
        , "      <div class='stat-value'>" ++ fmt2 initDist ++ "</div>"
        , "    </div>"
        , "    <div class='stat'>"
        , "      <div class='stat-label'>Optimised Distance</div>"
        , "      <div class='stat-value'>" ++ fmt2 bestDist ++ "</div>"
        , "    </div>"
        , "    <div class='stat'>"
        , "      <div class='stat-label'>Improvement</div>"
        , "      <div class='stat-value'>" ++ fmt2 improvement ++ "%</div>"
        , "    </div>"
        , "  </div>"
        , ""
        , "  <div class='summary'>"
        , "    The EA reduced the tour distance by "
          ++ fmt2 improvement ++ "% over 500 generations."
        , "  </div>"
        , ""
        , "</body>"
        , "</html>"
        ]


svgSize :: Double
svgSize = 500.0

svgPad :: Double
svgPad = 40.0

buildSvg :: [City]    
          -> Tour     
          -> String    
          -> String    
          -> String    
buildSvg cities tourIndices lineColour _title =
    let 
        scaled = scaleToSvg cities
        routeLines = concatMap (routeSegment scaled tourIndices lineColour)
                               [0 .. length tourIndices - 1]

        cityDots = concatMap (cityElement scaled) [0 .. length scaled - 1]

    in unlines
        [ "<svg viewBox='0 0 500 500' xmlns='http://www.w3.org/2000/svg'"
        , "     style='background:#0d0d1a; border-radius:8px;'>"
        , routeLines
        , cityDots
        , "</svg>"
        ]

scaleToSvg :: [City] -> [(Double, Double)]
scaleToSvg cities =
    let xs = map cityX cities
        ys = map cityY cities
        minX = minimum xs
        maxX = maximum xs
        minY = minimum ys
        maxY = maximum ys

        rangeX = maxX - minX
        rangeY = maxY - minY

        drawW = svgSize - 2 * svgPad
        drawH = svgSize - 2 * svgPad

        sx = if rangeX == 0 then 1.0 else drawW / rangeX
        sy = if rangeY == 0 then 1.0 else drawH / rangeY

        s = min sx sy

        scaledW = rangeX * s
        scaledH = rangeY * s
        offX = svgPad + (drawW - scaledW) / 2.0
        offY = svgPad + (drawH - scaledH) / 2.0

        -- converting one City to (svgX, svgY)
        convert c =
            ( offX + (cityX c - minX) * s
            , offY + (maxY - cityY c) * s   -- flip Y axis
            )

    in map convert cities


routeSegment :: [(Double, Double)]  
             -> Tour                
             -> String              
             -> Int                
             -> String              
routeSegment positions tourIndices col i =
    let n    = length tourIndices
        idxA = tourIndices !! i
        idxB = tourIndices !! ((i + 1) `mod` n)
        (x1, y1) = positions !! idxA
        (x2, y2) = positions !! idxB
    in  "  <line x1='" ++ fmt x1 ++ "' y1='" ++ fmt y1
        ++ "' x2='" ++ fmt x2 ++ "' y2='" ++ fmt y2
        ++ "' stroke='" ++ col
        ++ "' stroke-width='1.8' stroke-opacity='0.85'/>"

cityElement :: [(Double, Double)]  
            -> Int                  
            -> String               
cityElement positions idx =
    let (x, y) = positions !! idx
        cx = fmt x
        cy = fmt y
        lx = fmt (x + 7)
        ly = fmt (y - 5)
    in unlines
        [ "  <circle cx='" ++ cx ++ "' cy='" ++ cy
          ++ "' r='5' fill='white' stroke='#555' stroke-width='1'/>"
        , "  <text x='" ++ lx ++ "' y='" ++ ly
          ++ "' font-size='10' fill='#d17104' font-family='Arial'>"
          ++ show idx ++ "</text>"
        ]

fmt :: Double -> String
fmt d =
    let factor  = 100.0 :: Double
        rounded = fromIntegral (round (d * factor) :: Int) / factor
        s       = show rounded
    in  padDecimals s

fmt2 :: Double -> String
fmt2 = fmt

padDecimals :: String -> String
padDecimals s =
    case break (== '.') s of
        (whole, "")        -> whole ++ ".00"
        (whole, '.' : dec) ->
            case length dec of
                0 -> whole ++ ".00"
                1 -> whole ++ "." ++ dec ++ "0"
                _ -> whole ++ "." ++ take 2 dec
        _                  -> s