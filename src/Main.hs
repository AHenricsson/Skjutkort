{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE TemplateHaskell #-}
module Main (main) where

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
import PdfGeneration

-- GUI Stuff

data AppModel = AppModel {
    _chosenLane :: Int,
    _chosenCardNr :: Int,
    _chosenDicipline :: Text,
    _directory :: String
    --_card_data :: B.ByteString
} deriving (Eq, Show)

data AppEvent =
  AppInit
  | SetCard Int
  | SetLane Int
  | SetDicipline Text
  | SetDirectory FilePath -- Should be FilePath
  | MakePDF
  | FinishedPDF
  deriving (Eq, Show)

makeLenses 'AppModel

buildUI
    :: WidgetEnv AppModel AppEvent
    -> AppModel
    -> WidgetNode AppModel AppEvent
buildUI wenv model = widgetTree where
    widgetTree = hstack [vstack [
            label "Hello World! This is the label on the widgetTree vstack",
            spacer,
            hstack [
                label $ "Lane:" <> showt (model ^. chosenLane),
                spacer, 
                label $ "Card:" <> showt (model ^. chosenCardNr),
                spacer, 
                label $ "Dicipline:" <> showt (model ^. chosenDicipline)
                ],
            button "Click me" MakePDF,
            spacer,
            hstack [
                label "Gren:",
                spacer,
                textDropdownV (model ^. chosenDicipline) (\txt -> SetDicipline txt) (["Sitt", "Stå"] :: [Text])
            ],
            spacer,
            hstack [
                label "Bana:",
                spacer,
                numericFieldV (model ^. chosenLane) (\n -> SetLane n)
            ],
            spacer,
            hstack [
                label "Kort:",
                spacer,
                numericFieldV (model ^. chosenCardNr) (\n -> SetCard n)
            ],
            spacer
            --label $ showt (model ^. card_data)
        ] `styleBasic` [padding 10]]

handleEvent
    :: WidgetEnv AppModel AppEvent
    -> WidgetNode AppModel AppEvent
    -> AppModel
    -> AppEvent
    -> [AppEventResponse AppModel AppEvent]
handleEvent wenv node model event = case event of
    AppInit -> []
    SetDirectory path -> [Model (model & directory .~ path)]
    SetCard card -> [Model (model & chosenCardNr .~ card)]
    SetLane lane -> [Model (model & chosenLane .~ lane)]
    SetDicipline dicipline -> [Model (model & chosenDicipline .~ dicipline)]
    MakePDF -> [Task  $ do
        shotB <- B.readFile "Shot.MLD" -- Är det rätt sorts monad här?
        let rect = PDFRect 0 0 596 843
            cards = runGet deserialiseShotMLD shotB -- TODO: fixa bug när kortet är tomt
        Right timesRoman <- mkStdFont Times_Roman
        runPdf ("testGUI.pdf") (standardDocInfo { author="Märkesverktyg", compressed = False}) rect $ do
            myDocument timesRoman (cards!!0)
        return FinishedPDF]
    FinishedPDF -> []

createPDF :: AppEvent -> IO AppEvent
createPDF _ = do
    shotB <- B.readFile "Shot.MLD" -- Är det rätt sorts monad här?
    let rect = PDFRect 0 0 596 843
        cards = runGet deserialiseShotMLD shotB -- TODO: fixa bug när kortet är tomt
    Right timesRoman <- mkStdFont Times_Roman
    runPdf ("testGUI.pdf") (standardDocInfo { author="Märkesverktyg", compressed = False}) rect $ do
        myDocument timesRoman (cards!!0)
    return FinishedPDF

main :: IO ()
main = do
    -- expects arguments file, lane, card, dicipline
    --[file,lane,cardNr,dicipline] <- getArgs
    activeB <- B.readFile "Active.MLD"
    --shotB <- B.readFile "Shot.MLD"
    --let activeLanes = runGet deserialiseActive activeB
        --active5 = activeLanes!!5
    --print $ (runGet deserialiseActive activeB)!!25
    --print $ runGet getShot (B.drop 12 shotB)
    --print $ filter (not . isEmptyShot) (shots (head (runGet deserialiseShotMLD shotB)))
    --print $ splitByFiveSeries (head (runGet deserialiseShotMLD shotB))
    --print active5
    --Right fontData <- readType1Font testFont afm
    Right timesRoman <- mkStdFont Times_Roman
    --let rect = PDFRect 0 0 596 843
        --cards = runGet deserialiseShotMLD shotB -- TODO: fixa bug när kortet är tomt
        --card = cards!!0
        --fullTargetTestCard = cards!!35
        --nonEmptyCards = filter (not . isEmptyCard) cards
    --mapM_ (\(n,card) -> runPdf ("test"++(show n)++".pdf") (standardDocInfo { author="Märkesverktyg", compressed = False}) rect $ do 
    --runPdf ("test.pdf") (standardDocInfo { author="Märkesverktyg", compressed = False}) rect $ do 
        --myDocument timesRoman card
    --runPdf ("testFullTarget.pdf") (standardDocInfo { author="Märkesverktyg", compressed = False}) rect $ do 
        --myDocument timesRoman fullTargetTestCard
    --mapM_ (\(n,card) -> print ((show n) ++ " " ++ (show (isEmptyCard card)) ++ " " ++ (show $ length $ filter (not . isEmptyShot) (shots card)))) (zip [1..] cards)
    startApp model handleEvent buildUI config
    where
        config = [
            appWindowTitle "Märken",
            appWindowIcon "./assets/images/icon.png",
            appTheme darkTheme,
            appFontDef "Regular" "./assets/fonts/Roboto-Regular.ttf",
            appInitEvent AppInit
            ]
        model = AppModel 1 1 ("Sitt" :: Text) "./"

