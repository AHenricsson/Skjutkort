{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE TemplateHaskell #-}
module Megalink 
  ( Card
  , lane
  , cardNr
  , eventID
  , shots
  , Shot
  , CardInfo
  , deserialiseShotMLD
  , isEmptyShot
  , isEmptyCard
  , splitByFiveSeries
  , match
  , x
  , y
  , integerScore
  , shotNr
  , timestamp
  , showShortTimestamp
  , readCard
  , decimalScore
  , decimalPart
  , totalIntegerScore
  , totalDecimalScore
  , DecimalScore
  ) where

import qualified Data.ByteString.Lazy as B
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
import Data.Maybe
import GHC.Float
import TextShow

data Card = Card {
    lane :: Int,
    cardNr :: Int,
    eventID :: Int,
    shots :: [Shot]
} deriving (Eq, Show)

isEmptyCard :: Card -> Bool
isEmptyCard card = all isEmptyShot (shots card)

matchShots :: Card -> [Shot]
matchShots (Card _ _ _ shots) = filter match shots

totalIntegerScore :: Card -> Int
totalIntegerScore (Card _ _ _ shots) = sum $ map integerScore $ filter match shots

totalDecimalScore :: Card -> DecimalScore
totalDecimalScore (Card _ _ _ shots) = sum $ map decimalScore $ filter match shots

fiveShotSeries :: Card -> [[Shot]] -- Behöver bryta för serier också
fiveShotSeries (Card _ _ _ []) = []
fiveShotSeries (Card lane cardNr eventId shots) = (take 5 shots : fiveShotSeries (Card lane cardNr eventId (drop 5 shots)))

splitByFiveSeries :: Card -> [[[Shot]]]
splitByFiveSeries (Card _ _ _ shots) = map splitInFives $ splitByMajorSeries (match (head shots)) (filter (not . isEmptyShot) shots)

splitByMajorSeries :: Bool -> [Shot] -> [[Shot]]
splitByMajorSeries _ [] = []
splitByMajorSeries current shots = 
    (takeWhile (\shot -> current == match shot) shots) : (splitByMajorSeries (not current)  (dropWhile (\shot -> current == match shot) shots))

splitInFives :: [a] -> [[a]]
splitInFives [] = []
splitInFives xs = take 5 xs : splitInFives (drop 5 xs)

data Shot = Shot {
    shotNr :: Int,
    x :: Double,
    y :: Double,
    d :: Double,
    hundredth :: Int16,
    -- 2 byte unknown
    decimalScore :: DecimalScore, -- Not part of file format
    integerScore :: Int, -- Not part of file format
    temperature :: Int32,
    shotNumber :: Int32,
    timestamp :: Timestamp, -- TODO: add timestamp format
    time :: Int32, -- In hundreths of something?
    match :: Bool, -- encoded in file as 01 01 = sighters, 02 02 = match
    pressure :: (Int8, Int8, Int8, Int8),
    targetNumber :: Int8, -- Could be Int32?
    -- 3 bytes of something?
    feed :: Int16,
    -- 2 bytes of something
    hypCardNR :: Int8,
    shotData :: B.ByteString
} deriving (Eq, Show)

newtype DecimalScore = DecimalScore Int32 deriving (Eq)

instance Show DecimalScore where
    show (DecimalScore x) = show $ (fromIntegral x) / 10

instance Num DecimalScore where
    fromInteger x = DecimalScore $ fromInteger x
    (DecimalScore x) + (DecimalScore y) = DecimalScore $ x + y
    (DecimalScore x) * (DecimalScore y) = DecimalScore $ x * y
    (DecimalScore x) - (DecimalScore y) = DecimalScore $ x - y
    abs (DecimalScore x) = DecimalScore $ abs x
    signum (DecimalScore x) = DecimalScore $ signum x

--decimalPart :: Shot -> Int
decimalPart shot = (decimalScore shot) - (fromIntegral $ 10*(integerScore shot))

data Active = Active {
    activeLane :: !Int32,
    activeCardNr :: !Int16,
    offset :: !Int32,
    activeSeries :: !Int32,
    activeData :: B.ByteString
} deriving (Eq, Show)

data CardInfo = CardInfo {
    cardInfoLane :: Int,
    cardInfoCardNr :: Int,
    cardInfoPos :: Int,
    cardInfoData :: B.ByteString
}

data Timestamp = Timestamp {
    year :: Int,
    month :: Int,
    day :: Int,
    hour :: Int,
    minute :: Int,
    second :: Int,
    centisecond :: Int
} deriving (Eq)

leadingZero :: Int -> String
leadingZero x = if x < 10 then "0" ++ show x else show x

instance Show Timestamp where
    show (Timestamp year month day hour minute second centisecond) = 
        show year ++ "-" ++ leadingZero month ++ "-" ++ leadingZero day ++ " " ++ leadingZero hour ++ ":" ++ leadingZero minute ++ ":" ++ leadingZero second ++ "." ++ show centisecond

showShortTimestamp (Timestamp year month day hour minute second centisecond) = 
        show year ++ "-" ++ leadingZero month ++ "-" ++ leadingZero day ++ " " ++ leadingZero hour ++ ":" ++ leadingZero minute ++ ":" ++ leadingZero second

getTimestamp :: Get Timestamp
getTimestamp = do
    yy1 <- getInt8
    yy2 <- getInt8
    let year = (fromIntegral yy1) * 100 + (fromIntegral yy2)
    month <- getInt8
    day <- getInt8
    hour <- getInt8
    minute <- getInt8
    second <- getInt8
    centisecond <- getInt8
    return $ Timestamp 
        (fromIntegral year)
        (fromIntegral month) 
        (fromIntegral day) 
        (fromIntegral hour)
        (fromIntegral minute)
        (fromIntegral second)
        (fromIntegral centisecond)

deserialiseShotMLD :: Get [Card]
deserialiseShotMLD = do
    tick <- getInt32be
    header <- getWord32be
    shots <- deserialiseLst $ getCard 999 999
    return shots

deserialiseCardMLD :: Get [CardInfo]
deserialiseCardMLD = do
    tick <- getInt32be
    header <- getWord32be
    deserialiseLst getCardInfo

readCard :: String -> String -> Int -> Int -> IO Card
readCard cardFile shotFile lane cardNr = do
    cardBytes <- B.readFile cardFile
    shotsBytes <- B.readFile shotFile -- TODO: Äter det här onödigt mycket minne?
    let 
        cardMLD = runGet deserialiseCardMLD cardBytes
        cardInfo = fromJust $ find (\cardInfo -> cardInfoCardNr cardInfo == cardNr && cardInfoLane cardInfo == lane) cardMLD -- TODO: Hantara att detta kan vara Nothing
        offset = 8 + bytesPerCard * (cardInfoPos cardInfo)
        shotBytes = B.take (fromIntegral bytesPerCard) $ B.drop (fromIntegral offset) $ shotsBytes -- TODO: Äter det här onödigt mycket minne?
    return $ runGet (getCard lane cardNr) shotBytes

--findCard :: [CardInfo] -> Int -> Int -> Maybe Card
--findCard cards cardNr laneNr = 
    --let cardInfo = find (\cardInfo -> cardInfoCardNr cardInfo == cardNr && cardInfoLane cardInfo == laneNr) cards
    --in case cardInfo of
        --Nothing -> Nothing
        --Just cardInfo -> Just $ Card (cardInfoLane cardInfo) (cardInfoCardNr cardInfo) (cardInfoPos cardInfo) (cardInfoData cardInfo)


getCardInfo :: Get CardInfo
getCardInfo = do
    cardNr <- getInt16le
    lane <- getInt16le
    unknown <- getLazyByteString 5
    pos <- getInt32le
    unknownData <- getLazyByteString 99
    return (CardInfo (fromIntegral lane) (fromIntegral cardNr) (fromIntegral pos) unknownData)

getCard :: Int -> Int -> Get Card
getCard lane cardNr = do
    eventID <- getInt32be
    shots <- getBddLenLst getShot 603
    padding <- getLazyByteString 7
    return (Card lane cardNr (fromIntegral eventID) shots)

getShot :: Get Shot
getShot = do
    header <- getLazyByteString 3
    x <- getFloatle
    y <- getFloatle
    d <- getFloatle
    hundredth <- getInt16le
    let decimalScore = DecimalScore $ ceiling $ abs $ fromIntegral hundredth / 10
        integerScore = floor $ abs $ fromIntegral hundredth / 100
    unknown <- getLazyByteString 2
    temperature <- getInt32le
    shotNumber <- getInt32le
    timestamp <- getTimestamp
    time <- getInt32le
    matchData <- getWord16be
    let match = matchData == 0x0202
    pressureA <- getInt8
    pressureB <- getInt8
    pressureC <- getInt8
    pressureD <- getInt8
    targetNumber <- getInt8
    unknown <- getLazyByteString 3
    feed <- getInt16le
    unknown <- getLazyByteString 7
    hypCardNr <- getInt8
    shotData <- getLazyByteString 22
    return $ Shot (fromIntegral shotNumber) (float2Double x) (float2Double y) (float2Double d) hundredth decimalScore integerScore temperature shotNumber timestamp time match (pressureA,pressureB,pressureC,pressureD) targetNumber feed hypCardNr shotData

isEmptyShot :: Shot -> Bool
isEmptyShot shot = shot == Shot {shotNr = 0, x = 0.0, y = 0.0, d = 0.0, hundredth = 0, decimalScore = 0, integerScore = 0, temperature = 0, shotNumber = 0, timestamp = Timestamp 0 0 0 0 0 0 0, time = 0, match = False, pressure = (0,0,0,0), targetNumber = 0, feed = 0, hypCardNR = 0, shotData = "\NUL\NUL\NUL\NUL\NUL\NUL\NUL\NUL\NUL\NUL\NUL\NUL\NUL\NUL\NUL\NUL\NUL\NUL\NUL\NUL\NUL\NUL"}

getActive :: Get Active
getActive = Active <$> getInt32le <*> getInt16le <*> getInt32le <*> getInt32le <*> (getLazyByteString 14)

deserialiseActive :: Get [Active]
deserialiseActive = do
    tick <- getInt32be
    header <- getWord32be
    deserialiseLst getActive

getBddLenLst :: Get a -> Int -> Get [a]
getBddLenLst getter len = do
    empty <- isEmpty
    if empty || len == 0
        then return []
        else do
            v <- getter
            rest <- getBddLenLst getter (len - 1)
            return (v:rest)

deserialiseLst :: Get a -> Get [a]
deserialiseLst getter = do
    empty <- isEmpty
    if empty
        then return []
        else do
            v <- getter
            rest <- deserialiseLst getter
            return (v:rest)


bytesPerShot = 81
bytesPerCard = 4 + 7 + 603*bytesPerShot -- Each card contains 603 shots, and 11 extra bytes
