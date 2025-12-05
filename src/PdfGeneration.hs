{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE TemplateHaskell #-}
module PdfGeneration 
  ( myDocument
 ) 
where

import System.Environment
import qualified Data.ByteString.Lazy as B
import Control.Lens
import Control.Monad (sequence)
import Data.List
import Data.Text (Text, pack)
import Data.Binary
import Data.Binary.Get 
  (getInt32be
  , getInt32le
  , getInt16le
  , getInt8
  , getWord32be
  , getWord16be
  , getFloatle
  , getLazyByteString
  , isEmpty
  , runGet)
import Data.Int
import Data.Time.Clock
import Data.Time.Format
import GHC.Float
import TextShow
import Monomer
import Monomer.Widgets.Singles.NumericField  
  ( numericField
  , NumericFieldCfg
  )
import Graphics.PDF as PDF
import qualified Monomer.Lens as L

import Megalink

-- GUI Stuff

seriesPerPage = 8
rings = map (\n -> 5*n + 0.5) [0..9] -- ring sizes for air rifle target
inverseRing x =  round $ (50.5 - x)/5  -- ring sizes for air rifle target
sizeBlack = 30.5
ringwidth = 0.1 -- min 0.1 max 0.2
xmax = 596
ymax = 843
calibre = 4.5
pxPerMilimetre = 596/210

--myDocument :: PDFFont -> Card -> PDF ()
myDocument fontFamily currentTime card = do
    newSection ("Section") Nothing Nothing $ do
      newSection ("Subsection") Nothing Nothing $ do
        createPages fontFamily (map (filter (not . isEmptyShot))  $ concat (splitByFiveSeries card)) card $ currentTime

createPages :: AnyFont -> [[Shot]] -> Card -> UTCTime -> PDF ()
createPages _ [] _ _ = return ()
createPages font series card currentTime = do
    let remainder = (drop 8 series)
    page <- addPage Nothing
    createPageContent page (take 8 series) card font currentTime
    createPages font remainder card currentTime
    -- TODO: Hantera fallet att det är 7 i nästa
    if remainder == [] && length series == 8 -- Ensure end page is created
        then createPageContent page [] card font currentTime
        else return ()

drawEnd page card = do
    -- Stub
    return ()

--createPageContent :: PDFReference PDFPage -> [[Shot]] -> PDFFont -> PDF ()
createPageContent page series card fontFamily currentTime = drawWithPage page $ do
    let font = PDFFont fontFamily 20
        smallFont = PDFFont fontFamily 12
        nRows = ceiling $ (fromIntegral $ length series) / 2
    setWidth 0.5
    strokeColor PDF.black
    -- Debug
    --drawText $ PDF.text font 20 1 $ pack $ show $ length series
    --drawText $ PDF.text font 60 1 $ pack $ show $ map length series
    --drawText $ PDF.text font 60 21 $ pack $ show $ series!!2
    --drawText $ PDF.text font 40 1 $ pack $ show $ nRows
    -- End debug
    drawText $ PDF.text font 20 825 $ pack $ "Utskrivet: "
    drawText $ PDF.text font 20 805 $ pack $ (take 16 $ show currentTime)
    drawText $ PDF.text font 215 815 $ pack $ "Tavla: " ++ (show $ lane card) ++ " Skjutkort: " ++ (show $ cardNr card)
    drawText $ PDF.text font 410 825 $ pack $ (showShortTimestamp $ timestamp $ head $ shots card)
    drawText $ PDF.text font 410 805 $ pack $ (showShortTimestamp $ timestamp $ last $ filter (not . isEmptyShot) $ shots card)
    mapM_ (\(n,s) -> createSeriesImg fontFamily (seriesOffset n) 200 s) $ zip [1..8] series
    if length series < 8 then do
        let yOffset = 800 - (200 * (fromIntegral nRows + 1))
        --drawText $ PDF.text font 20 (2) $ pack $ "End: "
        drawText $ PDF.text font 20 (yOffset+180) $ pack $ "Totalt: " ++ (show $ totalIntegerScore card)
        drawText $ PDF.text font 20 (yOffset+160) $ pack $ "Decimalt: " ++ (show $ totalDecimalScore card)
        drawText $ PDF.text font 20 (yOffset+140) $ pack $ "Guld***: " ++ (show $ length $ filter (\s -> märkeSitt (sum s) == "Guld***") $ map (\s -> map integerScore s) $ concat $ splitByFiveSeries card) -- Inte shots utan ngt annat
        drawText $ PDF.text font 20 (yOffset+120) $ pack $ "Guld**: " ++ (show $ countAward "Guld**" card)
        drawText $ PDF.text font 20 (yOffset+100) $ pack $ "Guld*: " ++ (show $ countAward "Guld*" card)
        drawText $ PDF.text font 20 (yOffset+80) $ pack $ "Guld: " ++ (show $ countAward "Guld" card)
        drawText $ PDF.text font 20 (yOffset+60) $ pack $ "Silver: " ++ (show $ countAward "Silver" card)
        drawText $ PDF.text font 20 (yOffset+40) $ pack $ "Brons: " ++ (show $ countAward "Brons" card)
        drawText $ PDF.text font 20 (yOffset+20) $ pack $ "Musketör: " ++ (show $ countAward "Musketör" card)
        else return ()

-- TODO: Definiera färger
--createSeriesImg :: PDFFont -> (PDFFloat,PDFFloat) -> Int -> [Shot] -> PDF.Draw () --Graphics.PDF.Image
createSeriesImg fontFamily offset width shots = do 
    let sizePx = 200
        size = boxSizemm shots
        scaleFactor = 200/(boxSizemm shots)
        showBlack = ((sqrt 2) * size) > sizeBlack
        shotColour = if showBlack then (PDF.Rgb 0.67 0.67 0.67) else PDF.black
        shotNumberColour = if showBlack then (PDF.black) else PDF.white
        shotNumberOffset shot = if (shotNr shot) < 10 then 5 else 10 
        font = PDFFont fontFamily 20
        smallFont = PDFFont fontFamily 12
    -- Draw grid
    PDF.stroke $ Line 0 (snd offset) 596 (snd offset)
    PDF.stroke $ Line 0 (snd offset + 200) 596 (snd offset + 200)
    PDF.stroke $ Line (fst offset) (snd offset) (fst offset) (snd offset + 200)
    PDF.stroke $ Line (fst offset + 200) (snd offset) (fst offset + 200) (snd offset + 200)
    -- Sighter triangle
    if not $ match $ head shots then do
        --strokeColor PDF.green
        PDF.beginPath $ (150+(fst offset)) :+ (200+(snd offset))
        lineto $ (200+(fst offset)) :+ (150+(snd offset))
        lineto $ (200+(fst offset)) :+ (200+(snd offset))
        lineto $ (150+(fst offset)) :+ (200+(snd offset))
        fillPath
        PDF.closePath
        PDF.stroke $ Line (150+(fst offset)) (200+(snd offset)) (200+(fst offset)) (150+(snd offset))
        else return ()
    -- Draw rings
    strokeColor PDF.black
    setStrokeAlpha 1
    drawRings fontFamily (100+(fst offset),100+(snd offset)) (boxSizemm shots) 200
    -- Draw shots
    setStrokeAlpha 0.75
    fillColor shotColour
    mapM (\shot -> PDF.fill $ Circle (100+(fst offset) + scaleFactor*(x shot)) (100+(snd offset) + scaleFactor*(y shot)) (scaleFactor*calibre*0.5)) shots
    fillColor shotNumberColour
    mapM (\shot -> drawText $ PDF.text font (100+(fst offset) + scaleFactor*(x shot)-shotNumberOffset shot) (100+(snd offset) + scaleFactor*(y shot)-7.5) (pack $ show $ shotNr shot)) shots
    setStrokeAlpha 0.5
    strokeColor PDF.white
    mapM_ (\shot -> PDF.stroke $ Circle (100+(fst offset) + scaleFactor*(x shot)) (100+(snd offset) + scaleFactor*(y shot)) (scaleFactor*calibre*0.5)) shots
    strokeColor PDF.black
    -- Draw text
    fillColor PDF.black
    mapM_ (\pair -> 
        drawText $ 
            PDF.text 
            font 
            (210+(fst offset)) 
            (180+(snd offset)-((snd pair)*20))
            (pack $ (show $ shotNr $ fst pair) ++ ". " ++ (show $ integerScore $ fst pair))) 
        (zip shots [0..(fromIntegral (length shots)-1)])
    -- Draw Decimal parts
    mapM_ (\pair -> 
        drawText $ 
            PDF.text 
            smallFont
            (260+(fst offset)) 
            (180+(snd offset)-((snd pair)*20))
            (pack $ " (" ++ (show $ decimalScore $ fst pair) ++ ")")) 
        (zip shots [0..(fromIntegral (length shots)-1)])
    PDF.stroke $ Line (210+(fst offset)) (180+(snd offset)-(fromIntegral (length shots) * 20)+5) (210+(fst offset) + 98 - 20) (180+(snd offset) - (fromIntegral (length shots) * 20)+5)
    -- Draw final score
    -- TODO: Make bold
    drawText $ PDF.text font (210+(fst offset)) (180+(snd offset) - (fromIntegral ((length shots)+1) * 20)) (pack $ show $ sum $ map integerScore shots)
    drawText $ PDF.text font (210+(fst offset)) (180+(snd offset) - (fromIntegral ((length shots)+2) * 20)) (märke "Sitt" $ sum $ map integerScore shots)

seriesOffset :: Int -> (PDFFloat,PDFFloat)
seriesOffset n = [(0,600),(298,600),(0,400),(298,400),(0,200),(298,200),(0,0),(298,0)]!!(n-1)

boxSizemm :: [Shot] -> PDFFloat
boxSizemm shots = 2 * (1 + calibre + (maximum $ map (\shot -> max (abs $ x shot) (abs $ y shot)) shots))

märke :: String -> Int -> Text
märke "Sitt" score = märkeSitt score
märke "Stå" score = märkeStå score

märkeSitt :: Int -> Text
märkeSitt score
    | score == 50 = pack "Guld***"
    | score >= 49 = pack "Guld**"
    | score >= 48 = pack "Guld*"
    | score >= 46 = pack "Guld"
    | score >= 42 = pack "Silver"
    | score >= 38 = pack "Brons"
    | score >= 35 = pack "Musketör"
    | otherwise = pack ""

märkeStå :: Int -> Text
märkeStå score
    | score == 44 = pack "Guld***"
    | score >= 42 = pack "Guld**"
    | score >= 40 = pack "Guld*"
    | score >= 37 = pack "Guld"
    | score >= 34 = pack "Silver"
    | score >= 31 = pack "Brons"
    | score >= 35 = pack "Musketör"
    | otherwise = pack ""

countAward :: Text -> Card -> Int
countAward award card = length $ filter (\s -> märkeSitt (sum s) == award) $ map (\s -> map integerScore s) $ concat $ splitByFiveSeries card

drawRings fontFamily center size sizePx = do
    let ringsInPx = map (\ring -> ring * sizePx/size) rings
        partialRings = filter (\d -> d < ((sqrt 2) * sizePx) && d > sizePx) ringsInPx
        endpoints = map (\d -> 0.5*(sizePx - (sqrt $ d^2 - sizePx^2))) partialRings
        angles = map (\(d,pt) -> Radian $ acos (1 - ((sqrt 2)*pt)^2/(2*(d/2)^2))) (zip partialRings endpoints)
        origin = ((fst center) - 0.5*sizePx) :+ ((snd center) - 0.5*sizePx)
        showFullBlack = size > sizeBlack
        showBlack = ((sqrt 2) * size) > (sizeBlack-1)
        innerRingColour = if showBlack then PDF.white else PDF.black
        ringSizePx = 5*sizePx/size
        fontSize = floor $ ringSizePx/2
        font = PDFFont fontFamily $ fontSize
    -- draw black
    if showFullBlack 
        then do
            strokeColor PDF.black
            PDF.fill $ Circle (fst center) (snd center) (0.5*sizeBlack*sizePx/size)
        else if showBlack
            then do
                let endpoint = 0.5*(sizePx - (sqrt $ (sizeBlack)^2 - sizePx^2))
                    angle = Radian $ acos (1 - ((sqrt 2)*endpoint)^2/(2*(sizeBlack/2)^2))
                PDF.beginPath $ origin + (0 :+ head endpoints)
                arcto (head angles) $ ((fst center):+ (snd center))
                lineto $ ((realPart origin)+sizePx-endpoint) :+ (imagPart origin)
                arcto angle ((fst center):+ (snd center))
                lineto $ ((realPart origin)+sizePx) :+ ((imagPart origin)+sizePx-endpoint)
                arcto angle ((fst center):+ (snd center))
                lineto $ ((realPart origin)+endpoint) :+ ((imagPart origin)+sizePx)
                arcto angle ((fst center):+ (snd center))
                fillPath
                PDF.closePath
            else return ()
    -- Full rings
    strokeColor PDF.black
    mapM (\ring -> PDF.stroke $ Circle (fst center) (snd center) (0.5*ring * sizePx/size)) (filter (<= size) (drop 7 rings))
    strokeColor innerRingColour
    mapM (\ring -> PDF.stroke $ Circle (fst center) (snd center) (0.5*ring * sizePx/size)) (filter (<= size) (take 7 rings))
    -- Numbers
    let textX = (fst center) - 0.25*(fromIntegral fontSize)
    fillColor innerRingColour
    mapM (\ring -> drawText $ PDF.text font ((fst center)+0.5*ring * sizePx/size - 0.4*ringSizePx) ((snd center) - 0.25*(fromIntegral fontSize)) (pack $ show $ inverseRing ring)) (drop 2 (filter (<= size) rings))
    mapM (\ring -> drawText $ PDF.text font ((fst center)-(0.5*ring) * sizePx/size + 0.15*ringSizePx) ((snd center)-0.25*(fromIntegral fontSize)) (pack $ show $ inverseRing ring)) (drop 2 (filter (<= size) rings))
    mapM (\ring -> drawText $ PDF.text font textX ((snd center)+0.5*ring * sizePx/size - 0.4*ringSizePx) (pack $ show $ inverseRing ring)) (drop 2 (filter (<= size) rings))
    mapM (\ring -> drawText $ PDF.text font textX ((snd center)-(0.5*ring) * sizePx/size + 0.1*ringSizePx) (pack $ show $ inverseRing ring)) (drop 2 (filter (<= size) rings))
    -- outer rings
    fillColor PDF.black
    if showFullBlack
        then do
            mapM (\ring -> drawText $ PDF.text font ((fst center)+0.5*ring * sizePx/size - 0.4*ringSizePx) (snd center - 0.25*(fromIntegral fontSize)) (pack $ show $ inverseRing ring)) (drop 7 (filter (<= size) rings))
            mapM (\ring -> drawText $ PDF.text font ((fst center)-(0.5*ring) * sizePx/size + 0.15*ringSizePx) ((snd center)-0.25*(fromIntegral fontSize)) (pack $ show $ inverseRing ring)) (drop 7 (filter (<= size) rings))
            mapM (\ring -> drawText $ PDF.text font textX ((snd center)+0.5*ring * sizePx/size - 0.4*ringSizePx) (pack $ show $ inverseRing ring)) (drop 7 (filter (<= size) rings))
            mapM (\ring -> drawText $ PDF.text font textX ((snd center)-(0.5*ring) * sizePx/size + 0.1*ringSizePx) (pack $ show $ inverseRing ring)) (drop 7 (filter (<= size) rings))
            --mapM (\(endpoint, angle) -> makePartialRing origin center angle endpoint sizePx) (zip endpoints angles)
        else return [()]
    -- Partial rings
    if (partialRings /= [])
        then do
            strokeColor PDF.black -- Will always be black
            PDF.beginPath $ origin + (0 :+ head endpoints)
            moveto $ (realPart origin) :+ ((imagPart origin)+head endpoints)
            arcto (head angles) $ ((fst center):+ (snd center))
            strokePath
            PDF.closePath
            mapM (\(endpoint, angle) -> makePartialRing origin center angle endpoint sizePx) (zip endpoints angles)
        else return [()]
    --mapM (\(ring,end) -> PDF.stroke $ Arc (realPart origin) ((realPart origin) + end) ((imagPart origin) + end) (imagPart origin)) (zip endpoints partialRings)
    --mapM (\end -> drawText $ PDF.text font (realPart origin) (imagPart origin) (pack $ show end)) endpoints
    --drawText $ PDF.text font (realPart origin) ((imagPart origin)+20) (pack $ show size)
    --drawText $ PDF.text font (realPart origin) ((imagPart origin)+40) (pack $ show sizePx)
    --mapM (\(n,px) -> drawText $ PDF.text font (realPart origin) ((imagPart origin)+20*n) (pack $ show px)) (zip [1..10] partialRings)

makePartialRing origin center angle endpoint sizePx = do
    PDF.beginPath $ origin + (0 :+ endpoint)
    moveto $ (realPart origin) :+ ((imagPart origin)+endpoint)
    arcto angle ((fst center):+ (snd center))
    moveto $ ((realPart origin)+sizePx) :+ ((imagPart origin)+sizePx-endpoint)
    arcto angle ((fst center):+ (snd center))
    moveto $ ((realPart origin)+sizePx-endpoint) :+ (imagPart origin)
    arcto angle ((fst center):+ (snd center))
    moveto $ ((realPart origin)+endpoint) :+ ((imagPart origin)+sizePx)
    arcto angle ((fst center):+ (snd center))
    strokePath
    PDF.closePath

seriesText :: PDFFont -> (PDFFloat,PDFFloat) -> [Shot] -> PDFText ()
seriesText font offset shots = do
    -- setFont PDFFont
    textStart (100+(fst offset)) (100+(snd offset))
    displayText $ pack $ show $ sum $ map integerScore shots
