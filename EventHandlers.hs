{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE OverloadedStrings #-}

module EventHandlers where

import Graphics.UI.Threepenny.Core
import qualified Graphics.UI.Threepenny as UI
import Control.Monad (void)
import Types
import AceTH 
import qualified Data.Text as T

-- ============================================================================
-- Keyboard Shortcut Registrations
-- ============================================================================

createKeyboardEvents :: [ShortcutModel] -> UI ()
createKeyboardEvents = mapM_ createSingleKeyboardEvent

createSingleKeyboardEvent :: ShortcutModel -> UI ()
createSingleKeyboardEvent sm = do
  runFunction $ $(mkKeyTriggerJS) 
    (T.unpack (action sm) ++ "Command") 
    (T.unpack (win sm)) 
    (T.unpack (mac sm)) 
    (T.unpack (action sm))

-- ============================================================================
-- Editor Text Change Event Listener
-- ============================================================================

createEditorChangeEvent :: UI ()
createEditorChangeEvent = runFunction $(mkChangeTriggerJS)

-- ============================================================================
-- Dynamic UI Element Events - Consolidated FFI handler
-- ============================================================================

createDynamicButtonEvents :: [(Element, ButtonOption)] -> UI ()
createDynamicButtonEvents btnPairs =
  mapM_ attachButtonHandler btnPairs

-- | Attach click handler with FFI call
attachButtonHandler :: (Element, ButtonOption) -> UI ()
attachButtonHandler (btn, bOpt) = 
  void $ onEvent (UI.click btn) $ \_ -> do
    let cmdObj = buildCommandJson (btnAction bOpt) (btnParam bOpt) (btnSuccessMsg bOpt)
    runFunction $ ffi cmdObj

-- | Build JSON command object string
buildCommandJson :: T.Text -> Int -> T.Text -> String
buildCommandJson actName delta msg =
  "window.sendToHaskell({ \"type\": \"" ++ T.unpack actName ++ "\", \"paramVal\": " ++ show delta ++ ", \"msgVal\": \"" ++ T.unpack msg ++ "\" });"

-- ============================================================================
-- Theme Selection Event
-- ============================================================================

createThemeEvent :: Element -> [ThemeOption] -> UI ()
createThemeEvent themeSelect themeList = 
  void $ onEvent (UI.selectionChange themeSelect) $ \mIdx -> do
    let themeVal = themeFromIndex themeList (maybe 0 id mIdx)
        cmdObj = "window.sendToHaskell({ \"type\": \"ApplyTheme\", \"themeVal\": \"" 
                 ++ T.unpack themeVal ++ "\", \"msgVal\": \"🎨 エディタのテーマを切り替えました\" });"
    runFunction $ ffi cmdObj
