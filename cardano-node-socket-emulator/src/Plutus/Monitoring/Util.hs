{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeApplications #-}

module Plutus.Monitoring.Util
  ( Trace,
    handleLogMsgTrace,
    handleLogMsgTraceMap,
    runLogEffects,
    convertLog,
    stdoutTrace,
  )
where

import Cardano.Node.Emulator.Log qualified as L
import Control.Monad.IO.Class (MonadIO (..))
import Control.Tracer (Tracer (..), emit, traceWith)
import Data.Functor.Contravariant (contramap)
import Data.Text (Text)
import Data.Text.IO qualified as Text
import Polysemy (Embed, InterpreterFor, Member, Sem, insertAt, interpret)
import Polysemy.Embed (embed)
import Polysemy.Final (embedToFinal, runFinal)

-- | A tracer of leveled log messages.
type Trace m a = Tracer m (L.LogMessage a)

convertLog :: (Monad m) => (a -> b) -> Trace m b -> Trace m a
convertLog = contramap . fmap

-- | Print every message on stdout, prefixed by its level.
stdoutTrace :: (MonadIO m) => Trace m Text
stdoutTrace = Tracer $ emit $ \(L.LogMessage lvl content) ->
  liftIO $ Text.putStrLn $ "[" <> showLevel lvl <> "] " <> content
  where
    showLevel = \case
      L.Debug -> "Debug"
      L.Info -> "Info"
      L.Notice -> "Notice"
      L.Warning -> "Warning"
      L.Error -> "Error"
      L.Critical -> "Critical"
      L.Alert -> "Alert"
      L.Emergency -> "Emergency"

-- | Handle the 'LogMsg' effect by logging messages to a 'Trace'
handleLogMsgTrace ::
  forall a m effs.
  (Monad m, Member (Embed m) effs) =>
  Trace m a ->
  InterpreterFor (L.LogMsg a) effs
handleLogMsgTrace trace = interpret $
  \(L.LogMsg msg) -> embed $ traceWith trace msg

-- | Handle the 'LogMsg' effect by logging messages to a mapped 'Trace'
handleLogMsgTraceMap ::
  forall b a m effs.
  (Monad m, Member (Embed m) effs) =>
  (b -> a) ->
  Trace m a ->
  InterpreterFor (L.LogMsg b) effs
handleLogMsgTraceMap mapping = handleLogMsgTrace . convertLog mapping

runLogEffects ::
  forall m l a.
  (MonadIO m) =>
  Trace m l ->
  Sem '[L.LogMsg l, Embed m] a ->
  m a
runLogEffects trace =
  runFinal
    . embedToFinal
    . handleLogMsgTrace trace
    . insertAt @2
