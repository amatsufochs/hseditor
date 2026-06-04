{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

module AuditLog where

import GHC.Generics (Generic)
import Data.Time.Clock (UTCTime)
import Types
import Commands
import qualified Data.Map.Strict as Map
import qualified Data.Text as T

data AuditEntry = AuditEntry
  { aeTimestamp :: UTCTime
  , aeCommand   :: Command
  , aeOldState  :: AppState
  , aeNewState  :: AppState
  , aeDetails   :: T.Text
  } deriving (Show, Generic)

data AuditLog = AuditLog
  { alEntries       :: [AuditEntry]
  , alMaxSize       :: Int
  , alCommandCounts :: Map.Map T.Text Int
  } deriving (Show, Generic)

emptyAuditLog :: AuditLog
emptyAuditLog = AuditLog { alEntries = [], alMaxSize = 200, alCommandCounts = Map.empty }

-- | Extract command name efficiently without relying on Show typeclass
extractCommandName :: Command -> T.Text
extractCommandName cmd = case cmd of
  DeltaHeight {} -> "DeltaHeight"
  DeltaFontSize {} -> "DeltaFontSize"
  ApplyTheme {} -> "ApplyTheme"
  UpdateEditorDelta {} -> "UpdateEditorDelta"
  SaveFile {} -> "SaveFile"
  SetStatus {} -> "SetStatus"
  OpenFile {} -> "OpenFile"

-- | Append entry with optimized trimming and counting
appendEntry :: AuditEntry -> AuditLog -> AuditLog
appendEntry entry auditLog =
  let newEntries = entry : alEntries auditLog
      trimmed = take (alMaxSize auditLog) newEntries
      cmdName = extractCommandName (aeCommand entry)
      newCounts = Map.insertWith (+) cmdName 1 (alCommandCounts auditLog)
  in auditLog { alEntries = trimmed, alCommandCounts = newCounts }

-- | Generate audit summary with optimized text building
summarizeChanges :: AuditLog -> T.Text
summarizeChanges auditLog =
  let total = length (alEntries auditLog)
      countsStr = T.unlines $ map (\(cmd, n) -> cmd <> ": " <> T.pack (show n)) (Map.toList (alCommandCounts auditLog))
  in "Total changes: " <> T.pack (show total) <> "\n" <> countsStr
