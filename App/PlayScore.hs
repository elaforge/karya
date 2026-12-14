-- Copyright 2026 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

-- | Derive and play a score from the command line, without the GUI.  This is
-- shared by tscore and jscore.
module App.PlayScore (
    initialize
    , initializeMidi
    , loadCmdConfig
    , play
    , derive
) where
import qualified Control.Concurrent.MVar as MVar
import qualified Control.Exception as Exception
import qualified Data.List as List
import qualified Data.Map as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import qualified Data.Text.IO as Text.IO
import qualified Data.Vector as Vector

import qualified System.IO as IO

import qualified Util.Audio.PortAudio as PortAudio
import qualified Util.Log as Log
import qualified Util.Texts as Texts
import qualified Util.Thread as Thread

import qualified App.Config as App.Config
import qualified App.Path as Path
import qualified App.StaticConfig as StaticConfig
import qualified Cmd.Cmd as Cmd
import qualified Cmd.Performance as Performance
import qualified Cmd.SaveGitT as SaveGitT
import qualified Derive.DeriveSaved as DeriveSaved
import qualified Derive.LEvent as LEvent
import qualified Derive.Score as Score
import qualified Derive.ScoreT as ScoreT
import qualified Local.Config
import qualified Midi.Interface as Interface
import qualified Midi.Midi as Midi
import qualified Midi.MidiDriver as MidiDriver
import qualified Perform.Midi.Play as Midi.Play
import qualified Perform.Sc.Note as Sc.Note
import qualified Perform.Sc.Patch as Sc.Patch
import qualified Perform.Sc.Play as Sc.Play
import qualified Perform.Transport as Transport
import qualified Synth.StreamAudio as StreamAudio
import qualified Ui.Ui as Ui
import qualified Ui.UiConfig as UiConfig

import           Global
import           Types


-- | Initialize audio and MIDI.  The name identifies the program to the MIDI
-- driver.
initialize :: Text -> (Interface.Interface -> IO a) -> IO a
initialize name = PortAudio.initialize . initializeMidi name

initializeMidi :: Text -> (Interface.Interface -> IO a) -> IO a
initializeMidi name app =
    MidiDriver.initialize (untxt name) (const False) $ \case
        Left err -> errorIO $ "error initializing midi: " <> err
        Right midiInterface -> app =<< Interface.trackInterface midiInterface

loadCmdConfig :: Interface.Interface -> IO Cmd.Config
loadCmdConfig midiInterface = do
    staticConfig <- Local.Config.loadStaticConfig
    appDir <- Path.getAppDir
    saveDir <- Path.canonical $ Path.toAbsolute appDir App.Config.saveDir
    pure $ StaticConfig.cmdConfig appDir saveDir midiInterface
        staticConfig (SaveGitT.User "user" "name")

-- | Derive the block and play it, on the named audio device if given.  Wait
-- until it's done, or the user presses return.  The score path is where im
-- instruments render to.
play :: Text -> Maybe String -> Interface.Interface -> FilePath -> Ui.State
    -> Cmd.State -> BlockId -> IO ()
play name mbDevice midiInterface scorePath uiState cmdState blockId = do
    initializeInstruments uiState cmdState
    let (imEvents, logs) = derive uiState cmdState blockId
    mapM_ Log.write logs

    let start = 0 -- TODO from cmdline

    (procs, events) <- performIm scorePath cmdState uiState imEvents
        blockId
    playCtl <- Transport.playControl
    players <- Transport.activePlayers
    unless (null procs) $ do
        mbDevice <- traverse getDevice mbDevice
        playIm mbDevice scorePath players playCtl blockId start imEvents
            (getImInstruments uiState) procs

    let ((midiMsgs, scMsgs), logs) =
            DeriveSaved.perform cmdState uiState events
    mapM_ Log.write logs
    unless (null scMsgs) $ Sc.Play.play
        (Sc.Play.State { _playControl = playCtl, _players = players })
        (Sc.Note.PlayNotes { shift = 0, stretch = 1, notes = scMsgs })
        Nothing

    -- TODO since I have to wait for im, I may have to bump MIDI forward.
    -- Of course they won't be very in sync anyway...
    unless (null midiMsgs) $
        playMidi name playCtl players midiInterface cmdState uiState midiMsgs

    Thread.startLogged "kbd" $ do
        putStrLn "press return to stop player"
        _ <- IO.getLine
        Transport.stopPlayer playCtl
    putStrLn "waiting for players to complete..."
    Transport.waitPlayerStopped players
    Thread.delay 0.1 -- let threads print final logs before exiting
    putStrLn "done"

getDevice :: String -> IO StreamAudio.Device
getDevice name = do
    (devs, _) <- StreamAudio.getDevices
    maybe (errorIO $ "unknown device: " <> showt name) (pure . snd) $
        List.find ((==name) . fst) devs

initializeInstruments :: Ui.State -> Cmd.State -> IO ()
initializeInstruments uiState cmdState = do
    (result, logs) <- Cmd.eval uiState cmdState scInitialize
    case result of
        Left err -> Log.warn $ txt err
        Right () -> pure ()
    mapM_ Log.write logs

-- | Ask scsynth to load the patches.  TODO: if this gets slow, is there some
-- way to detect if the server is up to date and skip this?
scInitialize :: Cmd.CmdT IO ()
scInitialize = do
    insts <- Ui.getConfig $ Map.keys . UiConfig.unallocations
        . UiConfig.configAllocations
    patches <- mapMaybe Cmd.scPatch <$> mapM Cmd.getInstrument insts
    unless (null patches) $ liftIO $ do
        Sc.Play.addDefaultGroup
        scInitializePatches patches

scInitializePatches :: [Sc.Patch.Patch] -> IO ()
scInitializePatches patches = Sc.Play.version >>= \case
    Left err -> errorIO $ "can't initialize sc patches: " <> err
    Right msg -> do
        Text.IO.putStrLn $ "found scsynth: " <> msg
        Text.IO.putStrLn $ "loading patches: "
            <> Text.unwords (map (Texts.toText . Sc.Patch.name) patches)
        mapM_ Sc.Play.initializePatch patches
        ((), dur) <- Thread.timeActionText $ Sc.Play.sync
        Text.IO.putStrLn $ "sync took: " <> dur

-- * midi

playMidi :: Text -> Transport.PlayControl -> Transport.ActivePlayers
    -> Interface.Interface -> Cmd.State -> Ui.State
    -> [LEvent.LEvent Midi.WriteMessage] -> IO ()
playMidi name playCtl players midiInterface cmdState uiState midiMsgs = do
    wdevs <- Interface.writeDevices midiInterface
    mapM_ (Interface.connectWriteDevice midiInterface) (map fst wdevs)
    mvar <- MVar.newMVar uiState
    Midi.Play.play (midiState mvar) Nothing name midiMsgs Nothing
    where
    midiState mvar = Midi.Play.State
        { _playControl = playCtl
        , _players = players
        , _info = transportInfo mvar
        , _imEnd = Nothing
        }
    transportInfo mvar = Transport.Info
        { infoSendStatus = \status -> print status -- TODO
        , infoMidiWriter = Cmd.stateMidiWriter cmdState
        , infoMidiAbort = Interface.abort midiInterface
        , infoGetCurrentTime = Interface.now midiInterface
        -- This is unused by midi player, but Midi.Play wants it anyway
        , infoState = mvar
        }

-- * derive

derive :: Ui.State -> Cmd.State -> BlockId
    -> (Vector.Vector Score.Event, [Log.Msg])
derive uiState cmdState blockId = (Cmd.perfEvents perf, warns ++ logs)
    where
    (perf, logs) = Performance.derive uiState cmdState blockId
    warns = filter ((>=Log.Warn) . Log.msgPriority) (Cmd.perfLogs perf)

-- Derived from Solkattu.Play.deriveToDisk.
performIm :: FilePath -> Cmd.State -> Ui.State -> Vector.Vector Score.Event
    -> BlockId -> IO ([Performance.Process], Vector.Vector Score.Event)
performIm scorePath cmdState uiState events blockId = do
    let imConfig = Cmd.configIm (Cmd.stateConfig cmdState)
        lookupInst = either (const Nothing) Just
            . Cmd.stateLookupInstrument uiState cmdState
    (procs, nonIm) <- Performance.evaluateIm imConfig lookupInst scorePath
        0 1 blockId events
    pure (procs, nonIm)

playIm :: Maybe StreamAudio.Device -> FilePath -> Transport.ActivePlayers
    -> Transport.PlayControl -> BlockId -> RealTime
    -> Vector.Vector Score.Event -> Set ScoreT.Instrument
    -> [Performance.Process] -> IO ()
playIm mbDevice scorePath players playCtl blockId start events
        imInstruments procs = do
    putStrLn $ "\nim render:"
    forM_ procs $ \(cmd, args) ->
        putStrLn $ unwords $ "%" : cmd : args
    ready <- MVar.newEmptyMVar
    Thread.startLogged "play_im" $ do
        ok <- Performance.waitForSubprocesses
            (MVar.putMVar ready ())
            expectedInstruments
            (Set.fromList procs)
        unless ok $ Log.warn "background render had a problem"
    Log.debug $ "wait for instruments: " <> pretty expectedInstruments
    MVar.takeMVar ready
    let Transport.PlayControl quit = playCtl
    let muted = mempty
    Transport.playerStarted players
    Thread.startLogged "stream_audio" $
        StreamAudio.play False mbDevice quit scorePath blockId muted start
            `Exception.finally` Transport.playerStopped players
    pure ()
    where
    -- This is a bit too tricky.  I want to make sure all instruments have
    -- the chunk at 'start' rendered.  But I can only wait for im instruments,
    -- or I'll be waiting forever, and then only the ones that are actually
    -- used.  I could filter on start, but since im emits empty chunks for
    -- instruments that haven't started, it should be harmless to wait for them
    -- all.
    expectedInstruments = Vector.foldl' add mempty $
        Vector.filter ((`Set.member` imInstruments) . Score.eventInstrument)
        events
    add = flip $ Set.insert . Score.eventInstrument

getImInstruments :: Ui.State -> Set ScoreT.Instrument
getImInstruments = Set.fromList . map fst
    . filter (UiConfig.isImAllocation . snd) . Map.toList
    . (Ui.config#UiConfig.allocationsMap #$)
