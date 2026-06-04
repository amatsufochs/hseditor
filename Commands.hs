{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE RankNTypes #-}

module Commands where

import GHC.Generics (Generic)
import Types
import Lens.Micro ((.~), (&), (^.), Lens')
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as AesonKey
import qualified Data.Text as T
import Data.Sequence ((|>), (<|), (><))
import qualified Data.Sequence as Seq

-- ============================================================================
-- Unified Command Structure
-- ============================================================================

data Command
  = DeltaHeight { paramVal :: Int, msgVal :: T.Text }
  | DeltaFontSize { paramVal :: Int, msgVal :: T.Text }
  | ApplyTheme { themeVal :: T.Text, msgVal :: T.Text }
  | UpdateEditorDelta 
      { actionStr :: T.Text
      , startLine :: Int
      , startCol  :: Int
      , endLine   :: Int
      , endCol    :: Int
      , linesArr  :: [T.Text]
      }
  | SaveFile { pathVal :: FilePath, contentVal :: T.Text, msgVal :: T.Text }
  | SetStatus { msgVal :: T.Text }
  | OpenFile { pathVal :: FilePath, msgVal :: T.Text }
  deriving (Show, Eq, Generic)

instance Aeson.FromJSON Command where
  parseJSON = Aeson.withObject "Command" $ \obj -> do
    tStr <- obj Aeson..: AesonKey.fromString "type"
    case (tStr :: T.Text) of
      "DeltaHeight" -> DeltaHeight 
        <$> obj Aeson..: AesonKey.fromString "paramVal" 
        <*> obj Aeson..: AesonKey.fromString "msgVal"
      "DeltaFontSize" -> DeltaFontSize 
        <$> obj Aeson..: AesonKey.fromString "paramVal" 
        <*> obj Aeson..: AesonKey.fromString "msgVal"
      "ApplyTheme" -> ApplyTheme 
        <$> obj Aeson..: AesonKey.fromString "themeVal" 
        <*> obj Aeson..: AesonKey.fromString "msgVal"
      "UpdateEditorDelta" -> UpdateEditorDelta
        <$> obj Aeson..: AesonKey.fromString "actionStr"
        <*> obj Aeson..: AesonKey.fromString "startLine"
        <*> obj Aeson..: AesonKey.fromString "startCol"
        <*> obj Aeson..: AesonKey.fromString "endLine"
        <*> obj Aeson..: AesonKey.fromString "endCol"
        <*> obj Aeson..: AesonKey.fromString "linesArr"
      "SaveFile" -> SaveFile 
        <$> obj Aeson..: AesonKey.fromString "pathVal" 
        <*> pure "" 
        <*> obj Aeson..: AesonKey.fromString "msgVal"
      "SetStatus" -> SetStatus 
        <$> obj Aeson..: AesonKey.fromString "msgVal"
      "OpenFile" -> OpenFile 
        <$> obj Aeson..: AesonKey.fromString "pathVal" 
        <*> obj Aeson..: AesonKey.fromString "msgVal"
      _ -> fail "Unknown Command type"

-- ============================================================================
-- Command Handlers & Delta Application
-- ============================================================================

-- | Apply a modification with constraint checking
modifyWithConstraint 
  :: Lens' AppState Int
  -> (ConstraintsConfig -> Int)
  -> (ConstraintsConfig -> Int)
  -> Int
  -> T.Text
  -> AppState
  -> ConstraintsConfig
  -> (AppState, Maybe (IO ()))
modifyWithConstraint lensTarget getMin getMax delta msg state cc =
  let current     = state ^. lensTarget
      constrained = max (getMin cc) (min (getMax cc) (current + delta))
      fullMsg     = msg <> " (" <> T.pack (show constrained) <> ")"
  in (state & lensTarget .~ constrained & asTextResult .~ fullMsg, Nothing)

-- | Efficiently apply insert/remove deltas to sequence
applyDelta :: T.Text -> Int -> Int -> Int -> Int -> [T.Text] -> Seq.Seq T.Text -> Seq.Seq T.Text
applyDelta act sLine sCol eLine eCol ls currentSeq =
  let (beforeSeq, remaining) = Seq.splitAt sLine currentSeq
      (targetSeq, afterSeq)  = Seq.splitAt (eLine - sLine + 1) remaining
      newMiddleSeq = case act of
        "insert" -> 
          let originalRow = if Seq.null targetSeq then "" else Seq.index targetSeq 0
              (left, right) = T.splitAt sCol originalRow
              insertSeq = Seq.fromList ls
          in if Seq.length insertSeq <= 1
             then Seq.singleton (left <> T.concat ls <> right)
             else let midFirst = Seq.index insertSeq 0
                      midLast  = Seq.index insertSeq (Seq.length insertSeq - 1)
                      midBody  = Seq.drop 1 (Seq.take (Seq.length insertSeq - 1) insertSeq)
                  in ((left <> midFirst) <| midBody) |> (midLast <> right)
        "remove" ->
          let firstRow = if Seq.null targetSeq then "" else Seq.index targetSeq 0
              lastRow  = if Seq.null targetSeq then "" else Seq.index targetSeq (Seq.length targetSeq - 1)
              left     = T.take sCol firstRow
              right    = T.drop eCol lastRow
          in Seq.singleton (left <> right)
        _ -> targetSeq
  in beforeSeq >< newMiddleSeq >< afterSeq

-- | Handle commands with constraint checking
handleCommandWithConstraints :: Command -> AppState -> ConstraintsConfig -> (AppState, Maybe (IO ()))
handleCommandWithConstraints cmd state cc = case cmd of
  DeltaHeight delta msg -> 
    modifyWithConstraint asHeight (hcMin . heightConstraints) (hcMax . heightConstraints) delta msg state cc

  DeltaFontSize delta msg -> 
    modifyWithConstraint asFontSize fontSizeMin fontSizeMax delta msg state cc

  UpdateEditorDelta act sLine sCol eLine eCol ls ->
    let newSeq = applyDelta act sLine sCol eLine eCol ls (state ^. asEditorValue)
    in (state & asEditorValue .~ newSeq, Nothing)

  _ -> handleCommand cmd state

-- | Handle simple commands
handleCommand :: Command -> AppState -> (AppState, Maybe (IO ()))
handleCommand cmd state = case cmd of
  ApplyTheme theme msg -> (state & asTheme .~ theme & asTextResult .~ msg, Nothing)
  SaveFile _ _ msg -> (state & asTextResult .~ msg, Nothing)
  SetStatus msg -> (state & asTextResult .~ msg, Nothing)
  OpenFile path msg -> (state & asSavePath .~ path & asTextResult .~ msg, Nothing)
  _ -> (state, Nothing)

-- ============================================================================
-- Command Validation
-- ============================================================================

validateCommand :: Command -> Either T.Text Command
validateCommand cmd = case cmd of
  ApplyTheme theme _ -> if T.null theme then Left "Theme name cannot be empty" else Right cmd
  SaveFile path _ _  -> if null path then Left "File path cannot be empty" else Right cmd
  _                  -> Right cmd
