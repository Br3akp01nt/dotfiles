{-# LANGUAGE TupleSections #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE FlexibleContexts #-}

module Main where

import qualified Data.Map as M
import           Data.Bifunctor                 (Bifunctor (first))
import           Data.Ratio                     ((%))
import qualified Data.Time.Clock                as C
import           XMonad                         hiding (restart)
import           XMonad.Layout.Accordion
import           XMonad.Layout.CircleEx
import           XMonad.Layout.Combo            (combineTwo)
import           XMonad.Layout.ComboP           (SwapWindow (..))
import qualified XMonad.Layout.Spacing          as SPC
import           XMonad.Layout.Tabbed
import           XMonad.Layout.TwoPane          (TwoPane (TwoPane))
import           XMonad.Layout.WindowNavigation
import           XMonad.Util.EZConfig           (additionalKeys,
                                                 additionalKeysP)
import XMonad.Util.SpawnOnce (spawnOnOnce)
import Data.Traversable (for)
import Data.Foldable (for_)
import XMonad.Layout.PerWorkspace (onWorkspaces, onWorkspace)
import Data.Word (Word64)
import XMonad.Actions.SpawnOn (manageSpawn)


modmask = mod1Mask

main :: IO ()
main = case myLayout of
         WL l -> xmonad
           $ def
           { layoutHook = SPC.spacingWithEdge 15 $ windowNavigation l
           , modMask = modmask
           , terminal = term
           , normalBorderColor = "#185c1f"
           , focusedBorderColor = "#58b8a5"
           , focusFollowsMouse = False
           , clickJustFocuses = True
           , startupHook = do
               startup
               for_ (M.assocs initWorkspaces) $ \(id, ($ id) -> i) -> do
                 wiStartup i
           , manageHook = mconcat
              [ manageHook def
              , manageSpawn
              ]
           } `additionalKeys` keybinds
  where
    startup = do
      "XMonad started" `dzen` 4

initWorkspaces :: M.Map WorkspaceId (WorkspaceId -> WorkspaceInit)
initWorkspaces = M.fromList
  [ ("1", ) $ \id -> WorkspaceInit
    { wiStartup = do
        spawnOnOnce id "firefox"
        spawnOnOnce id term
    , wiLayout = defaultLayout
    }
  ]

term = "xfce4-terminal -e tmux"

data WorkspaceInit = WorkspaceInit
  { wiStartup :: X ()
  , wiLayout :: WorkspaceLayout
  }

data WorkspaceLayout
  =  forall l
  .  (LayoutClass l Window, Read (l Word64))
  => WL { unWL :: l Window }

myLayout =
    foldr
      (\(id, wiLayout . ($ id) -> WL l) (WL a) ->
         WL $ onWorkspace id l a)
      defaultLayout
      (M.assocs initWorkspaces)

defaultLayout :: WorkspaceLayout
defaultLayout = WL $
  Full
  ||| combineTwo (TwoPane (1 % 10) (1 % 4)) Accordion (Mirror Accordion)
  ||| Accordion

keybinds :: [((KeyMask, KeySym), X ())]
keybinds =
    [ ((modmask, xK_q), "rebuilding and restarting xmonad" `dzen` 4 >> restart)
    ]
    <>
    map (first (modmask .|. controlMask .|. shiftMask, )) windowSwaps
  where
    windowSwaps =
      [ (xK_Left,  sendMessage $ Move L)
      , (xK_Down,  sendMessage $ Move D)
      , (xK_Up,    sendMessage $ Move U)
      , (xK_Right, sendMessage $ Move R)
      , (xK_s,     sendMessage SwapWindow)
      ]

restart :: X ()
restart = spawn $ unlines
  [ "if type xmonad;"
  , "  then xmonad --recompile && xmonad --restart;"
  , "  else xmessage xmonad not in \\$PATH: \"$PATH\";"
  , "fi"
  ]

dzen :: String -> Int -> X ()
dzen m t = spawn $ "echo '" <> m <> "' | dzen2 -p " <> show t

