{-# LANGUAGE TemplateHaskell #-}

module AceTH where

import Language.Haskell.TH
import Graphics.UI.Threepenny.Core (ffi)

-- | Keyboard shortcut registration macro with optimized command dispatch
mkKeyTriggerJS :: Q Exp
mkKeyTriggerJS = 
  [| ffi "window.myEditor.commands.addCommand({ \
        \  name: %1, bindKey: { win: %2, mac: %3 }, \
        \  exec: function(editor, args) { \
        \    if(window.event) { window.event.preventDefault(); window.event.stopPropagation(); } \
        \    var act = %4; \
        \    var cmdMap = { \
        \      'SaveText': { type: 'SaveFile', pathVal: '', contentVal: '', msgVal: '' }, \
        \      'SizeUp': { type: 'DeltaHeight', paramVal: 5, msgVal: '' }, \
        \      'SizeDown': { type: 'DeltaHeight', paramVal: -5, msgVal: '' }, \
        \      'FontUp': { type: 'DeltaFontSize', paramVal: 2, msgVal: '' }, \
        \      'FontDown': { type: 'DeltaFontSize', paramVal: -2, msgVal: '' } \
        \    }; \
        \    if (cmdMap[act]) { window.sendToHaskell(cmdMap[act]); } \
        \    return false; \
        \  } \
        \});" |]

-- | Global bridge setup - bidirectional communication with sync flags
mkSetupGlobalBridgeJS :: Q Exp
mkSetupGlobalBridgeJS = 
  [| ffi "window.isSyncing = false; \
         \window.sendToHaskell = function(cmdObj) { \
         \  var jsonStr = JSON.stringify(cmdObj); \
         \  %1(jsonStr); \
         \}; \
         \window.syncFromHaskell = function(txt) { \
         \  if (window.myEditor.getValue() !== txt) { \
         \    window.isSyncing = true; \
         \    window.myEditor.setValue(txt, 1); \
         \    window.isSyncing = false; \
         \  } \
         \}; \
         \window.loadFromHaskell = function(txt) { \
         \  window.isSyncing = true; \
         \  window.myEditor.setValue(txt, -1); \
         \  window.myEditor.session.getUndoManager().reset(); \
         \  window.isSyncing = false; \
         \};" |]

-- | Real-time delta change notification macro
mkChangeTriggerJS :: Q Exp
mkChangeTriggerJS = 
  [| ffi "window.myEditor.on('change', function(delta) { \
         \  if (window.isSyncing) return; \
         \  window.sendToHaskell({ \
         \    type: 'UpdateEditorDelta', \
         \    actionStr: delta.action, \
         \    startLine: delta.start.row, \
         \    startCol: delta.start.column, \
         \    endLine: delta.end.row, \
         \    endCol: delta.end.column, \
         \    linesArr: delta.lines \
         \  }); \
         \});" |]
