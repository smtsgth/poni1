-- | The side panel: backgrounds, music and sound volumes, and pause.
module Jelly.SidePanel (wireSidePanel) where

import Prelude

import Data.Array (length, mapWithIndex)
import Data.Foldable (for_)
import Data.Int (fromString, round)
import Data.Maybe (Maybe(..))
import Data.Number as Number
import Effect (Effect)
import Effect.Random (randomInt)
import Effect.Ref as Ref
import Jelly.App (App, applyTile)
import Jelly.Dom as D
import Jelly.Ids as Id
import Jelly.Game (togglePause)
import Jelly.Music as Music
import Jelly.Settings (Settings)
import Jelly.Settings as S
import Jelly.Sound as A
import Jelly.Backgrounds (names, setPage, tiles)

-- | Minutes and seconds, as 5:07 (rounded to whole seconds).
mmss :: Number -> String
mmss sec = show (t / 60) <> ":" <> (if t `mod` 60 < 10 then "0" else "") <> show (t `mod` 60)
  where
  t = round sec

-- | The beep that lets the player hear the effects volume while setting it.
volumeTest :: A.Beep
volumeTest = { hz: 660.0, sec: 0.12, wave: A.Sine, vol: 0.2, slide: 1.5 }

-- | Fill and connect the side panel: the board pattern list (with "random each game"), the
-- | page painting list, the music list (all songs, one, or none, with each song's length), the
-- | two volume sliders (the effects slider plays a beep so the level can be heard) and the
-- | pause buttons.
wireSidePanel :: App -> Settings -> Effect Unit
wireSidePanel app set = do
  -- board background (tiled)
  bgsel <- D.byId Id.boardBackground
  D.setOptions bgsel (mapWithIndex (\i t -> { value: show i, label: t.name }) tiles <> [ { value: S.randomTile, label: "ゲームごとにランダム" } ])
  D.setValue bgsel (if set.randomTheme then S.randomTile else show set.theme)
  D.onChange bgsel \v -> do
    case fromString v of
      Just t -> do
        Ref.modify_ (_ { theme = t, randomTheme = false }) app.g
        S.saveTheme t
      Nothing -> do
        t <- randomInt 0 (length tiles - 1)
        Ref.modify_ (_ { theme = t, randomTheme = true }) app.g
        S.saveRandomTheme
    applyTile app
  -- page background (paintings)
  pagebg <- D.byId Id.pageBackground
  D.setOptions pagebg (mapWithIndex (\i n -> { value: show i, label: n }) names)
  D.setValue pagebg (show set.page)
  D.bodyAttr "data-page" "on"
  setPage set.page
  D.onChange pagebg \v -> for_ (fromString v) \i -> do
    Ref.modify_ (_ { page = i }) app.g
    S.savePage i
    setPage i
  -- music
  bgm <- D.byId Id.bgm
  D.setOptions bgm
    ( [ { value: Music.bgmCode Music.AllSongs, label: "全曲じゅんばん" } ]
        <> mapWithIndex (\i s -> { value: Music.bgmCode (Music.OneSong i), label: show (i + 1) <> ". " <> s.name <> "（" <> mmss s.seconds <> "）" }) Music.songTitles
        <> [ { value: Music.bgmCode Music.NoBgm, label: "なし" } ]
    )
  D.setValue bgm (Music.bgmCode set.bgm)
  D.onChange bgm \v -> do
    let m = Music.parseBgm v
    S.saveBgm m
    Music.setMode app.music app.notify m
  -- volume
  vol <- D.byId Id.volume
  D.setValue vol (show set.volume)
  A.setVolume set.volume
  D.onInput vol \v -> for_ (Number.fromString v) \x -> do
    A.setVolume x
    S.saveVolume x
  sfx <- D.byId Id.sfxVolume
  D.setValue sfx (show set.sfxVolume)
  A.setSfxVolume set.sfxVolume
  D.onInput sfx \v -> for_ (Number.fromString v) \x -> do
    A.setSfxVolume x
    S.saveSfxVolume x
    A.beep volumeTest
  -- pause
  for_ [ Id.pause, Id.resume ] \id -> D.byId id >>= \el -> D.onClick el (togglePause app)
