-- | Practice games of the neural CPU against itself, in a worker where the
-- | browser allows one and on the page otherwise.
module Jelly.Practice (practice, endPractice, pausePracticeForPlay) where

import Prelude

import Data.Array (mapMaybe)
import Data.Foldable (traverse_)
import Data.Int (fromString)
import Data.Maybe (Maybe(..), isNothing)
import Data.String (Pattern(..), joinWith, split)
import Effect (Effect)
import Effect.Random (randomInt)
import Effect.Ref as Ref
import FFI.Worker as W
import Jelly.App (App)
import Jelly.Brain (keep, progress, renderBrain)
import Jelly.Dom as D
import Jelly.Net as Net
import Jelly.Train (SelfPlay, finished, newSelfPlay, scores, tick)

-- | Practice runs in slices of about this many milliseconds so the page stays alive.
sliceMs :: Number
sliceMs = 50.0

-- | Exploration and step size while practising.
practiceExplore :: Number
practiceExplore = 0.05

practiceRate :: Number
practiceRate = 0.005

-- | Show one finished practice game.
gameDone :: Int -> Int -> Array Int -> Effect Unit
gameDone k total points =
  progress ("練習中… " <> show k <> "/" <> show total <> " 試合（直前の対戦 " <> joinWith " 対 " (map show points) <> "）")

-- | End practice, whether it ran its course or was stopped.
endPractice :: App -> String -> Effect Unit
endPractice app message = do
  Ref.modify_ (_ { training = false }) app.g
  Ref.read app.worker >>= traverse_ W.terminate
  Ref.write Nothing app.worker
  progress message
  renderBrain app

-- | Practice in a worker goes on during play; practice on the page would slow
-- | the game down, so it ends when a game starts.
pausePracticeForPlay :: App -> Effect Unit
pausePracticeForPlay app = do
  g <- Ref.read app.g
  worker <- Ref.read app.worker
  when (g.training && isNothing worker) (endPractice app "ゲーム開始のため練習を中断しました")

-- | Practice games against itself: in a worker where the browser allows one, so
-- | play carries on undisturbed, and otherwise on the page, a slice at a time.
practice :: App -> Int -> Int -> Effect Unit
practice app total players = do
  Ref.modify_ (_ { training = true }) app.g
  renderBrain app
  W.spawn "js/worker.js" >>= case _ of
    Just w -> inWorker w
    Nothing -> inline 1
  where
  done = "練習おわり：" <> show total <> " 試合ぶん学習しました"

  -- one request at a time: the worker plays a game and sends back the network
  inWorker w = do
    count <- Ref.new 0
    Ref.write (Just w) app.worker
    let
      request = do
        m <- Ref.read app.brain
        seed <- randomInt 1 2000000000
        W.post w (joinWith ";" [ show players, show practiceExplore, show practiceRate, show seed, Net.toText m.net ])
    W.onMessage w \msg -> do
      g <- Ref.read app.g
      when g.training case split (Pattern ";") msg of
        [ points, text' ] | Just net <- Net.fromText text' -> do
          keep app (\m -> m { net = net, games = m.games + 1 })
          k <- Ref.modify (_ + 1) count
          gameDone k total (mapMaybe fromString (split (Pattern ",") points))
          if k >= total then endPractice app done else request
        _ -> switchToPage count
    W.onError w (switchToPage count)
    request

  -- the worker is unavailable (or failed): carry on on the page
  switchToPage count = do
    g <- Ref.read app.g
    when g.training do
      k <- Ref.read count
      Ref.read app.worker >>= traverse_ W.terminate
      Ref.write Nothing app.worker
      inline (k + 1)

  inline from = game from
    where
    game k = do
      m <- Ref.read app.brain
      seed <- randomInt 1 2000000000
      play k (newSelfPlay m.net practiceExplore practiceRate players seed)
    play k sp = do
      g <- Ref.read app.g
      when g.training do
        t0 <- D.nowMs
        sp' <- slice t0 sp
        if finished sp' then do
          keep app (\m -> m { net = sp'.net, games = m.games + 1 })
          gameDone k total (scores sp')
          if k >= total then endPractice app done else D.after 0 (game (k + 1))
        else D.after 0 (play k sp')
    slice t0 sp
      | finished sp = pure sp
      | otherwise = do
          let sp' = ticks 20 sp
          t <- D.nowMs
          if t - t0 > sliceMs then pure sp' else slice t0 sp'
    ticks :: Int -> SelfPlay -> SelfPlay
    ticks n sp = if n <= 0 || finished sp then sp else ticks (n - 1) (tick sp)
