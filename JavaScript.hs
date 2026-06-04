{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE OverloadedStrings #-}

module JavaScript where

import Graphics.UI.Threepenny.Core
import qualified Graphics.UI.Threepenny as UI
import Control.Monad (void)
import AceTH
import qualified Data.Text as T

-- ============================================================================
-- Editor Initialization & Setup
-- ============================================================================

initializeAceEditor :: Element -> String -> UI ()
initializeAceEditor editorDiv modeStr = do
  runFunction $ ffi "var editor = ace.edit(%1); \
                    \editor.session.setMode(%2); \
                    \window.myEditor = editor; \
                    \var resizeObserver = new ResizeObserver(function() { window.myEditor.resize(); }); \
                    \resizeObserver.observe(%1);" editorDiv modeStr

setupGlobalBridge :: (String -> IO ()) -> UI ()
setupGlobalBridge hsCallback = do
  jsCb <- ffiExport hsCallback
  runFunction $ $(mkSetupGlobalBridgeJS) jsCb

-- ============================================================================
-- Editor Content & Appearance Management
-- ============================================================================

syncEditorValue :: T.Text -> UI ()
syncEditorValue txt = runFunction $ ffi "window.syncFromHaskell(%1);" (T.unpack txt)

loadEditorValue :: T.Text -> UI ()
loadEditorValue txt = runFunction $ ffi "window.loadFromHaskell(%1);" (T.unpack txt)

-- ============================================================================
-- Theme & Font Size
-- ============================================================================

applyTheme :: T.Text -> UI ()
applyTheme theme = runFunction $ ffi "window.myEditor.setTheme(%1);" (T.unpack theme)

setEditorFontSize :: Int -> UI ()
setEditorFontSize size = runFunction $ ffi "window.myEditor.setFontSize(%1 + 'px');" size

-- ============================================================================
-- Layout & Resizing
-- ============================================================================

triggerEditorResize :: UI ()
triggerEditorResize = runFunction $ ffi "setTimeout(function() { window.myEditor.resize(); }, 50);"

applyEditorHeight :: Element -> Int -> [(T.Text, T.Text)] -> UI ()
applyEditorHeight editorDiv height dynamicStyles = do
  let heightStyle = ("height", show height ++ "vh")
      styles = heightStyle : map (\(k, v) -> (T.unpack k, T.unpack v)) dynamicStyles
  void $ element editorDiv # set UI.style styles
