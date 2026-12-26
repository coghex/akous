-- | Read tracks, instruments, their recordings and MIDI scores from files, and play a
-- track through the sound card. Or prepare synthesized and sampled instruments, render
-- timed notes and effects to stereo memory, and write the result to a WAV file.
--
-- Music and effects meet only at the output. Music instruments pass through
-- their group, if they have one, and then the music bus. Effects have their own
-- voices and a level, and none of the music's processing.
module Akous
    ( RenderSettings (..)
    , Instrument (..)
    , Mode (..)
    , Oscillator (..)
    , Waveform (..)
    , Noise (..)
    , NoiseColor (..)
    , Sample (..)
    , Loop (..)
    , Recording (..)
    , Envelope (..)
    , Formant (..)
    , LadderFilter (..)
    , Control (..)
    , ControlledSetting (..)
    , Event (..)
    , Action (..)
    , Score
    , loadScore
    , scoreEvents
    , Track
    , loadTrack
    , trackFiles
    , trackInstruments
    , trackTitle
    , trackAbout
    , trackMusic
    , LoadError (..)
    , Music (..)
    , Channel (..)
    , Group (..)
    , Compressor (..)
    , Reverb (..)
    , MusicBus (..)
    , defaultMusicBus
    , Effects (..)
    , Effect (..)
    , Trigger (..)
    , Placement (..)
    , Rendering (..)
    , Audio
    , audioRate
    , audioFrames
    , audioSamples
    , audioPeak
    , writeWav
    , RenderError (..)
    , render
    , loadInstrument
    -- * Playing live
    , withAkous
    , Akous
    , Settings (..)
    , Output (..)
    , defaultSettings
    , prepareTrack
    , Prepared
    , preparedSeconds
    , play
    , pause
    , resume
    , stop
    , seek
    , setMusicLevel
    , Accepted (..)
    , status
    , Status (..)
    , MusicState (..)
    ) where

import Akous.Audio (Audio (..), audioPeak, audioSamples, foldPieces, writeWav)
import Akous.Engine (Material, Performance, createPerformance, destroyPerformance)
import Akous.Fault (Fault (..), framesIn, validTime, within)
import Akous.Instrument
import Akous.InstrumentFile (loadInstrument)
import Akous.Live
import Akous.LoadError (LoadError (..))
import Akous.Mix
import Akous.RenderError (RenderError (..), allocationError)
import Akous.Score (Action (..), Event (..), Score, eventsAt, loadScore)
import Akous.TrackFile (Drum (..), Patch (..), Track (..), loadTrack)
import Control.Exception (bracket, finally, mask, onException, throwIO, try)
import Control.Monad (foldM, forM_, unless, when)
import Data.Bifunctor (first)
import Data.Containers.ListUtils (nubOrd)
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import qualified Data.Vector as Boxed
import qualified Data.Vector.Storable as Vector
import Data.Word (Word64)
import Foreign.C.Types (CDouble (..), CFloat (..), CInt (..), CSize (..), CUInt (..))
import Foreign.Concurrent (newForeignPtr)
import Foreign.ForeignPtr (ForeignPtr, finalizeForeignPtr, mallocForeignPtrArray, withForeignPtr)
import Foreign.Marshal.Array (advancePtr)
import Foreign.Marshal.Utils (fromBool)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (sizeOf)

-- | Music and effects have separate pools of voices. When the music's is full
-- a new note takes the voice of another. That of the effects is shared by all of them,
-- and when it is full a new effect is skipped.
data RenderSettings = RenderSettings
    { sampleRate :: Int
    , voiceCount :: Int
    , effectVoiceCount :: Int
    , noiseSeed :: Word64
    } deriving (Eq, Show)

-- | A score, the instruments that perform it and the way they are mixed.
data Music = Music
    { musicChannels :: [Channel]
    , musicGroups :: [Group]
    , musicEvents :: [Event]
    , musicBus :: MusicBus
    } deriving (Eq, Show)

-- | Groups are numbered from one in the order of 'musicGroups'. An instrument
-- in no group goes straight to the music bus.
--
-- The level, from zero to one, and the pan apply after those of the instrument.
--
-- The channels with one choke number, which is any from one, cut each other's notes
-- and their own, whatever the mode of their instruments. A note does so when it starts,
-- as on a 'Mono' instrument, unless it has no source.
data Channel = Channel
    { channelInstrument :: Instrument
    , channelGroup :: Maybe Int
    , channelLevel :: Double
    , channelPan :: Double
    , channelChoke :: Maybe Int
    } deriving (Eq, Show)

-- | Effects, when each is triggered, and a level for all of them. That ranges from zero to
-- four, and one leaves them unchanged. Triggers are in order of frame, and those sharing a
-- frame start in list order.
data Effects = Effects
    { effectsList :: [Effect]
    , effectTriggers :: [Trigger]
    , effectsLevel :: Double
    } deriving (Eq, Show)

-- | One note of an instrument, which varies each time that it is triggered.
--
-- One of its instruments plays, chosen at random. If there are two or more, it is never the
-- one that played last. Each instrument by itself is driven as it would be in music, and a
-- 'Mono' one cuts only what it plays itself in this effect. The takes of a sample go on in
-- turn for each effect.
--
-- A trigger is skipped if the effect already sounds as often as its limit allows, or if no
-- voice is free. One that is skipped cuts nothing, uses no take and did not play. A note
-- sounds until its release has ended. One that has been cut, or that the new one would
-- cut, does not count for the limit, but it keeps its voice for the 5 ms in which it fades.
--
-- The variations depend on 'noiseSeed', on the place of the trigger among all triggers, on the
-- effect, and on which of its instruments played last.
data Effect = Effect
    { effectInstruments :: [Instrument]
    -- ^ At least one, and each has a source at the key and velocity.
    , effectKey :: Int
    , effectVelocity :: Int
    -- ^ Both from 0 to 127.
    , effectHoldMs :: Double
    -- ^ How long the note is held, to the nearest frame, before its release begins.
    , effectLevel :: Double
    -- ^ From zero to one. It applies after the instrument's own.
    , effectPitchVariationCents :: Double
    -- ^ From 0 to 1200. The note goes up or down by at most this much. That moves its
    -- oscillators and recordings, also those that do not follow pitch, and nothing else.
    , effectLevelVariationDb :: Double
    -- ^ From 0 to 60. The note is quieter by at most this much.
    , effectLimit :: Maybe Int
    -- ^ How many of its notes can sound at once, at least 1. Without it only the voices
    -- of all effects limit them.
    } deriving (Eq, Show)

-- | Play an effect, starting at exactly the given frame. Effects are numbered from one in the
-- order of 'effectsList'.
data Trigger = Trigger
    { triggerFrame :: Word64
    , triggerEffect :: Int
    , triggerPlacement :: Placement
    } deriving (Eq, Show)

-- | Where an effect sounds, this time: a level from zero to one and a pan from -1 to 1. They
-- apply after the level and pan of its instrument, and after its own level.
data Placement = Placement
    { placementLevel :: Double
    , placementPan :: Double
    } deriving (Eq, Show)

-- | The output, whether any of it had to be clamped to full scale, and how many
-- effects were skipped, because of their limit or because every effect voice was busy.
data Rendering = Rendering
    { renderedAudio :: Audio
    , outputClamped :: Bool
    , skippedEffects :: Word64
    }

-- | The events of a score at a sample rate, in order, and its length in frames,
-- which is when its last track ends. Any rate that 'render' accepts will do.
--
-- Each frame is the nearest to the exact time, and the later of two that are
-- equally near. A score that ends beyond the last frame that a 'Word64' can hold
-- is an error.
scoreEvents :: Int -> Score -> Either RenderError ([Event], Word64)
scoreEvents rate score = do
    validateRate "sampleRate" rate
    maybe (Left (RenderError "the score is too long: it ends beyond the last frame at this sampleRate"))
        Right (eventsAt rate score)

-- | The music of a track at a sample rate, and its length in frames: that of the
-- score, and then the tail. The exact value of the tail's 'Double' is rounded to the
-- nearest frame, and the later of two that are equally near. A length beyond the last
-- frame that a 'Word64' can hold is an error.
--
-- 'musicChannels' holds only the channels that the track lists, in the order of
-- their MIDI numbers, and the events are numbered to match. Controller changes on
-- other channels are dropped. The groups are in the order of their names.
--
-- In place of a channel with a drum kit there is one for each entry of the kit, in
-- the order of their keys. A note goes to the channel of the entry for its key, and
-- has the key that the entry plays. A controller change becomes one event for each
-- entry, in the same order. A note-off on a key that the kit does not list is dropped.
trackMusic :: Int -> Track -> Either RenderError (Music, Word64)
trackMusic rate track = do
    (events, end) <- scoreEvents rate (trackScore track)
    let total = toInteger end + floor (toRational (trackTailSeconds track) * fromIntegral rate + 1 / 2)
    when (total > toInteger (maxBound :: Word64)) $
        Left (RenderError "the track is too long: its tail ends beyond the last frame at this sampleRate")
    pure (Music
        { musicChannels = concatMap seated (Map.toList (trackChannels track))
        , musicGroups = trackGroups track
        , musicEvents = concatMap routed events
        , musicBus = trackBus track
        }, fromInteger total)
  where
    seated (_, (Single instrument, group)) = [Channel instrument group 1 0 Nothing]
    seated (midi, (Kit drums, group)) =
        [ Channel (drumInstrument drum) group (drumLevel drum) (drumPan drum)
            ((\name -> chokes Map.! (midi, name)) <$> drumChoke drum)
        | drum <- Map.elems drums ]
    -- A name belongs to its MIDI channel.
    chokes = Map.fromList (zip (nubOrd [ (midi, name) | (midi, (Kit drums, _)) <- Map.toList (trackChannels track)
                                                      , Just name <- map drumChoke (Map.elems drums) ]) [1 ..])
    -- The place of each MIDI channel in musicChannels, or of each entry of its kit
    -- together with the key that the entry plays.
    (_, places) = Map.mapAccum placed 1 (trackChannels track)
    placed next (patch, _) = case patch of
        Single _ -> (next + 1, Left next)
        Kit drums -> Right <$> Map.mapAccum (\place drum -> (place + 1, (place, drumKey drum))) next drums
    routed (Event frame midi action) = case (Map.lookup midi places, action) of
        (Nothing, _) -> []
        (Just (Left place), _) -> [Event frame place action]
        (Just (Right drums), NoteOn key velocity) ->
            [Event frame place (NoteOn played velocity) | Just (place, played) <- [Map.lookup key drums]]
        (Just (Right drums), NoteOff key) ->
            [Event frame place (NoteOff played) | Just (place, played) <- [Map.lookup key drums]]
        (Just (Right drums), ControlChange _ _) -> [Event frame place action | (place, _) <- Map.elems drums]

data Instruments
data CoreEffect
data CoreEffects
data Cue

-- An unsafe call holds up every other Haskell thread, so only calls that take a
-- short, fixed time are unsafe.
foreign import ccall safe "akous_material_create" cMaterial
    :: CUInt -> Word64 -> CSize -> CSize -> CSize -> CSize -> IO (Ptr Material)
foreign import ccall safe "akous_material_destroy" cMaterialDestroy :: Ptr Material -> IO ()
foreign import ccall unsafe "akous_material_instruments" cMaterialInstruments :: Ptr Material -> IO (Ptr Instruments)
foreign import ccall safe "akous_effect_create" cEffect
    :: CUInt -> CSize -> CUInt -> CUInt -> CDouble -> CDouble -> CDouble -> CDouble -> CSize -> IO (Ptr CoreEffect)
foreign import ccall safe "akous_effect_destroy" cEffectDestroy :: Ptr CoreEffect -> IO ()
foreign import ccall unsafe "akous_effect_instruments" cEffectInstruments :: Ptr CoreEffect -> IO (Ptr Instruments)
foreign import ccall safe "akous_effect_prepare" cEffectPrepare :: Ptr CoreEffect -> IO CInt
foreign import ccall safe "akous_effects_create" cEffects :: Word64 -> CSize -> CDouble -> IO (Ptr CoreEffects)
foreign import ccall safe "akous_effects_destroy" cEffectsDestroy :: Ptr CoreEffects -> IO ()
foreign import ccall safe "akous_cue_create" cCue :: Ptr CoreEffects -> Ptr CoreEffect -> IO (Ptr Cue)
foreign import ccall safe "akous_cue_destroy" cCueDestroy :: Ptr Cue -> IO ()
foreign import ccall safe "akous_trigger" cTrigger
    :: Ptr CoreEffects -> Ptr Cue -> Word64 -> CDouble -> CDouble -> IO ()
foreign import ccall safe "akous_instrument" cInstrument
    :: Ptr Instruments -> CSize -> CSize -> CSize -> CSize -> CSize -> CSize -> CDouble -> CDouble -> CDouble -> IO CInt
foreign import ccall unsafe "akous_place" cPlace :: Ptr Instruments -> CSize -> CDouble -> CDouble -> IO ()
foreign import ccall safe "akous_oscillator" cOscillator
    :: Ptr Instruments -> CSize -> CSize -> CInt -> CDouble -> CDouble -> CDouble -> CDouble -> IO CInt
foreign import ccall unsafe "akous_noise" cNoise
    :: Ptr Instruments -> CSize -> CSize -> CInt -> CDouble -> IO ()
foreign import ccall safe "akous_sample" cSample
    :: Ptr Instruments -> CSize -> CSize -> CUInt -> CInt -> CUInt -> CUInt -> CUInt -> CUInt
    -> CDouble -> CSize -> CSize -> IO CInt
foreign import ccall unsafe "akous_lane" cLane
    :: Ptr Instruments -> CSize -> CSize -> CSize -> CDouble -> IO ()
foreign import ccall safe "akous_take" cTake
    :: Ptr Instruments -> CSize -> CSize -> CSize -> CUInt -> Ptr CFloat -> CSize
    -> CSize -> CSize -> CSize -> IO CInt
foreign import ccall unsafe "akous_formant" cFormant
    :: Ptr Instruments -> CSize -> CSize -> CDouble -> CDouble -> CDouble -> IO ()
foreign import ccall unsafe "akous_envelope" cEnvelope
    :: Ptr Instruments -> CSize -> CInt -> CDouble -> CDouble -> CDouble -> CDouble -> IO ()
foreign import ccall unsafe "akous_filter" cFilter
    :: Ptr Instruments -> CSize -> CDouble -> CDouble -> CDouble -> CDouble -> IO ()
foreign import ccall unsafe "akous_event" cEvent
    :: Ptr Material -> CSize -> Word64 -> CSize -> Word64 -> CInt -> CUInt -> CUInt -> IO ()
foreign import ccall unsafe "akous_change" cChange
    :: Ptr Material -> CSize -> Word64 -> CSize -> CInt -> CDouble -> IO ()
foreign import ccall unsafe "akous_between" cBetween :: CDouble -> CDouble -> CInt -> CDouble -> CDouble
foreign import ccall unsafe "akous_join_group" cJoinGroup :: Ptr Material -> CSize -> CSize -> IO ()
foreign import ccall unsafe "akous_group_drive" cGroupDrive :: Ptr Material -> CSize -> CDouble -> IO ()
foreign import ccall unsafe "akous_group_compressor" cGroupCompressor
    :: Ptr Material -> CSize -> CDouble -> CDouble -> CDouble -> CDouble -> IO ()
foreign import ccall safe "akous_group_reverb" cGroupReverb
    :: Ptr Material -> CSize -> CDouble -> CDouble -> IO ()
foreign import ccall unsafe "akous_music_compressor" cMusicCompressor
    :: Ptr Material -> CDouble -> CDouble -> CDouble -> CDouble -> IO ()
foreign import ccall unsafe "akous_music_softener" cMusicSoftener :: Ptr Material -> CDouble -> IO ()
foreign import ccall unsafe "akous_music_levels" cMusicLevels
    :: Ptr Material -> CDouble -> CDouble -> CDouble -> IO ()
foreign import ccall safe "akous_prepare" cPrepare :: Ptr Material -> IO CInt
foreign import ccall safe "akous_render" cRender
    :: Ptr Performance -> Ptr CoreEffects -> CSize -> Ptr CFloat -> IO CInt
foreign import ccall unsafe "akous_resume" cResume :: Ptr Performance -> IO ()
foreign import ccall unsafe "akous_skipped" cSkipped :: Ptr CoreEffects -> IO Word64

-- | Render the sum of the requested block lengths. Each length must be
-- positive; an empty list renders zero frames. All input is validated before
-- preparing the C core. One performance goes on across the blocks.
render :: RenderSettings -> Music -> Effects -> [Int] -> IO (Either RenderError Rendering)
render settings music effects blocks =
    case validate settings music effects blocks of
        Left err -> pure (Left err)
        Right frames -> try $ do
            checkRecordings (concatMap effectInstruments (effectsList effects))
            material <- newMaterial (sampleRate settings) (noiseSeed settings) music
            withForeignPtr material (renderAudio frames) `finally` finalizeForeignPtr material
  where
    renderAudio frames material =
        created (cEffects (noiseSeed settings) (fromIntegral (effectVoiceCount settings)) (realToFrac (effectsLevel effects)))
            cEffectsDestroy $ \voices ->
        withEach (withCue voices) (effectsList effects) $ \cues ->
        created (createPerformance material (voiceCount settings) 0) destroyPerformance $ \performance -> do
            cResume performance
            buffer <- mallocForeignPtrArray (2 * frames)
            let start = Progress 0 (zip [1 ..] (effectTriggers effects)) False
            Progress _ _ clamped <- withForeignPtr buffer $ \samples ->
                foldM (renderBlock performance voices (Boxed.fromList cues) samples) start blocks
            Rendering (Audio (sampleRate settings) frames buffer) clamped <$> cSkipped voices
    withCue voices effect act = do
        core <- newEffect (sampleRate settings) effect
        (withForeignPtr core $ \prepared -> created (cCue voices prepared) cCueDestroy act)
            `finally` finalizeForeignPtr core
    created create = bracket (allocated create)

-- How far a rendering has come: its next frame, the triggers to come with their numbers, and
-- whether any of the output was clamped.
data Progress = Progress !Int ![(Word64, Trigger)] !Bool

-- The core starts an effect at the next frame that it renders, so render up to each trigger.
renderBlock :: Ptr Performance -> Ptr CoreEffects -> Boxed.Vector (Ptr Cue) -> Ptr CFloat -> Progress -> Int -> IO Progress
renderBlock _ _ _ _ progress 0 = pure progress
renderBlock performance voices cues samples (Progress frame triggers clamped) frames = do
    let (due, later) = span ((<= fromIntegral frame) . triggerFrame . snd) triggers
        untilNext = case later of
            (_, next) : _ -> fromIntegral (min (fromIntegral frames) (triggerFrame next - fromIntegral frame))
            [] -> frames
    forM_ due $ \(number, Trigger _ effect (Placement level pan)) ->
        cTrigger voices (cues Boxed.! (effect - 1)) number (realToFrac level) (realToFrac pan)
    now <- cRender performance voices (fromIntegral untilNext) (samples `advancePtr` (2 * frame))
    renderBlock performance voices cues samples (Progress (frame + untilNext) later (clamped || now /= 0)) (frames - untilNext)

-- Hold one resource for each member of a list while something runs.
withEach :: (a -> (b -> IO r) -> IO r) -> [a] -> ([b] -> IO r) -> IO r
withEach with = go []
  where
    go held [] act = act (reverse held)
    go held (next : rest) act = with next $ \one -> go (one : held) rest act

-- | Prepare a track to be played by an 'Akous', at the rate of its output. This does the slow
-- work, so that 'play' does not have to, and no other call waits for it. The track is held
-- to the rules of 'render' at that rate: one that could be loaded can still be wrong for it,
-- such as one with a cutoff above half of it. It is also an error if the 'Akous' is closed,
-- or is by the time that the track is ready.
--
-- The result can be played any number of times. It keeps the track's recordings in memory
-- until nothing refers to it any more.
prepareTrack :: Akous -> Track -> IO (Either RenderError Prepared)
prepareTrack akous track = prepareWith akous $ \rate voices seed ->
    case trackMusic rate track of
        Left err -> pure (Left err)
        Right (music, frames) -> case validate (RenderSettings rate voices 1 seed) music (Effects [] [] 1) [] of
            Left err -> pure (Left err)
            Right _ -> try ((, frames) <$> newMaterial rate seed music)

-- | Everything about valid music that does not change while it plays. It is freed when
-- nothing refers to it any more.
newMaterial :: Int -> Word64 -> Music -> IO (ForeignPtr Material)
newMaterial rate seed music = do
    checkRecordings instruments
    newFilled create cMaterialDestroy fill
  where
    create = cMaterial (fromIntegral rate) seed (count (musicChannels music))
        (count (musicGroups music)) (count notes) (count changes)
    fill material = do
        set <- cMaterialInstruments material
        forM_ (zip3 [0..] (cutGroups [(channelInstrument channel, channelChoke channel) | channel <- musicChannels music]) instruments) $
            \(index, cutGroup, instrument) -> prepareInstrument set rate index cutGroup instrument
        prepareEvents material notes
        forM_ (zip [0..] changes) $ \(index, (frame, channel, setting, value)) ->
            cChange material index frame (fromIntegral (channel - 1)) (fromIntegral (fromEnum setting)) value
        prepareMix material set rate music
        requireAllocation (cPrepare material)
    instruments = map channelInstrument (musicChannels music)
    -- Notes are numbered by their place in this list, and their noise depends on
    -- the number, so what makes no sound stays out of it.
    notes = filter (not . isControl . eventAction) (musicEvents music)
    isControl action = case action of
        ControlChange _ _ -> True
        _ -> False
    changes = [ (frame, channel, controlSetting control, askedOf control value)
              | Event frame channel (ControlChange controller value) <- musicEvents music
              , Just control <- [Map.lookup (channel, controller) controls] ]
    controls = Map.fromList [ ((channel, controlNumber control), control)
                            | (channel, seat) <- zip [1 ..] (musicChannels music)
                            , control <- instrumentControls (channelInstrument seat) ]

-- | What a valid effect plays, which does not change while it is used. It is freed when
-- nothing refers to it any more.
newEffect :: Int -> Effect -> IO (ForeignPtr CoreEffect)
newEffect rate effect = newFilled create cEffectDestroy fill
  where
    instruments = effectInstruments effect
    create = cEffect (fromIntegral rate) (count instruments) (fromIntegral (effectKey effect))
        (fromIntegral (effectVelocity effect)) (fromInteger (round (framesIn rate (effectHoldMs effect))))
        (realToFrac (effectLevel effect)) (realToFrac (effectPitchVariationCents effect))
        (realToFrac (effectLevelVariationDb effect)) (maybe 0 fromIntegral (effectLimit effect))
    fill core = do
        set <- cEffectInstruments core
        forM_ (zip3 [0..] (cutGroups (map (, Nothing) instruments)) instruments) $
            \(index, cutGroup, instrument) -> prepareInstrument set rate index cutGroup instrument
        requireAllocation (cEffectPrepare core)

-- Something of the core that is created, and then filled before anything else sees it.
newFilled :: IO (Ptr a) -> (Ptr a -> IO ()) -> (Ptr a -> IO ()) -> IO (ForeignPtr a)
newFilled create destroy fill = mask $ \restore -> do
    made <- allocated create
    pointer <- newForeignPtr made (destroy made)
    restore (withForeignPtr pointer fill) `onException` finalizeForeignPtr pointer
    pure pointer

-- The cut group of each instrument, as the core counts them, given its choke number.
-- Those with one choke number share the group of the first of them.
cutGroups :: [(Instrument, Maybe Int)] -> [CSize]
cutGroups seats = zipWith cutGroupOf [1 ..] seats
  where
    cutGroupOf own (instrument, choke) = case choke of
        Just shared -> chokeGroups Map.! shared
        Nothing | instrumentMode instrument == Mono -> own
                | otherwise -> 0
    chokeGroups = Map.fromListWith min [(shared, own) | (own, (_, Just shared)) <- zip [1 ..] seats]

-- Long enough to need foldPieces, so not part of validate.
checkRecordings :: [Instrument] -> IO ()
checkRecordings instruments = forM_ audios $ \audio -> do
    valid <- foldPieces (\ok piece -> ok && Vector.all (\x -> x >= -1 && x <= 1) piece) True audio
    unless valid (throwIO (RenderError "recordingAudio"))
  where
    audios = [ recordingAudio take' | instrument <- instruments
                                    , sample <- instrumentSamples instrument, take' <- sampleTakes sample ]

count :: [a] -> CSize
count = fromIntegral . length

-- What a controller's value asks its setting to be.
askedOf :: Control -> Int -> CDouble
askedOf (Control _ setting from to) value =
    cBetween (realToFrac from) (realToFrac to) (fromBool (setting == FilterCutoff)) (fromIntegral value / 127)

allocated :: IO (Ptr a) -> IO (Ptr a)
allocated create = create >>= \made -> made <$ when (made == nullPtr) allocationError

requireAllocation :: IO CInt -> IO ()
requireAllocation action = action >>= \ok -> when (ok == 0) allocationError

prepareInstrument :: Ptr Instruments -> Int -> CSize -> CSize -> Instrument -> IO ()
prepareInstrument set rate index cutGroup instrument = do
    requireAllocation $
        cInstrument set index (fromIntegral (length (oscillators instrument)))
            (fromIntegral (length (noises instrument)))
            (fromIntegral (length (instrumentSamples instrument)))
            (fromIntegral (length (instrumentFormants instrument)))
            cutGroup
            (realToFrac (instrumentDrive instrument))
            (realToFrac (instrumentLevel instrument))
            (realToFrac (instrumentPan instrument))
    forM_ (zip [0..] (oscillators instrument)) $ \(i, osc) ->
        requireAllocation $
            cOscillator set index i (fromIntegral (fromEnum (waveform osc)))
                (realToFrac (footage osc)) (realToFrac (detuneCents osc))
                (realToFrac (oscillatorLevel osc)) (realToFrac (oscillatorPan osc))
    forM_ (zip [0..] (noises instrument)) $ \(i, noise) ->
        cNoise set index i (fromIntegral (fromEnum (noiseColor noise))) (realToFrac (noiseLevel noise))
    forM_ (zip [0..] (instrumentSamples instrument)) $ uncurry (prepareSample set index)
    forM_ (zip [0..] (instrumentFormants instrument)) $ \(i, Formant hz q gain) ->
        cFormant set index i (realToFrac hz) (realToFrac q) (realToFrac gain)
    prepareEnvelope 0 (amplitudeEnvelope instrument)
    forM_ (ladderFilter instrument) $ \filt -> do
        prepareEnvelope 1 (filterEnvelope filt)
        cFilter set index (realToFrac (cutoffHz filt)) (realToFrac (resonance filt))
            (realToFrac (envelopeOctaves filt)) (realToFrac (velocityOctaves filt))
  where
    prepareEnvelope kind env =
        cEnvelope set index kind (frames (attackMs env)) (frames (decayMs env))
            (realToFrac (sustain env)) (frames (releaseMs env))
    frames = realToFrac . framesIn rate

prepareSample :: Ptr Instruments -> CSize -> CSize -> Sample -> IO ()
prepareSample set instrument index sample = do
    requireAllocation $
        cSample set instrument index (fromIntegral (sampleKey sample))
            (fromBool (sampleFollowsPitch sample))
            (fromIntegral lowestKey) (fromIntegral highestKey)
            (fromIntegral lowestVelocity) (fromIntegral highestVelocity)
            (realToFrac (sampleLevel sample))
            (fromIntegral (length (sampleLanes sample)))
            (fromIntegral (length (sampleTakes sample)))
    forM_ (zip [0..] (sampleLanes sample)) $ \(i, pan) ->
        cLane set instrument index i (realToFrac pan)
    forM_ (zip [0..] (sampleTakes sample)) $ \(i, Recording rate audio) -> do
        let (start, end, crossfade) = maybe (0, 0, 0) (loopSamples rate) (sampleLoop sample)
        requireAllocation $ Vector.unsafeWith audio $ \values ->
            cTake set instrument index i (fromIntegral rate) (castPtr values)
                (fromIntegral (Vector.length audio))
                (fromInteger start) (fromInteger end) (fromInteger crossfade)
  where
    (lowestKey, highestKey) = sampleKeys sample
    (lowestVelocity, highestVelocity) = sampleVelocities sample

prepareMix :: Ptr Material -> Ptr Instruments -> Int -> Music -> IO ()
prepareMix material set rate music = do
    forM_ (zip [0..] (musicChannels music)) $ \(index, channel) -> do
        cPlace set index (realToFrac (channelLevel channel)) (realToFrac (channelPan channel))
        forM_ (channelGroup channel) (cJoinGroup material index . fromIntegral)
    forM_ (zip [0..] (musicGroups music)) $ \(index, group) -> do
        forM_ (groupDrive group) (cGroupDrive material index . realToFrac)
        forM_ (groupCompressor group) (prepareCompressor (cGroupCompressor material index))
        forM_ (groupReverb group) $ \reverb ->
            cGroupReverb material index (realToFrac (reverbAmount reverb)) (realToFrac (reverbDecaySeconds reverb))
    forM_ (musicCompressor bus) (prepareCompressor (cMusicCompressor material))
    forM_ (musicTopHz bus) (cMusicSoftener material . realToFrac)
    cMusicLevels material (maybe 0 realToFrac (musicSaturation bus)) (realToFrac (musicLevel bus))
        (realToFrac (musicCeiling bus))
  where
    bus = musicBus music
    frames = realToFrac . framesIn rate
    prepareCompressor send compressor =
        send (realToFrac (thresholdDb compressor)) (realToFrac (ratio compressor))
            (frames (compressorAttackMs compressor)) (frames (compressorReleaseMs compressor))

-- Pair note-offs with note-on IDs before rendering, even if the target will
-- already have been stolen. The render thread needs only scan its voice pool.
-- There are no controller changes among these events.
prepareEvents :: Ptr Material -> [Event] -> IO ()
prepareEvents material events = go Map.empty (zip [0..] events)
  where
    go _ [] = pure ()
    go held ((index, Event frame channel action) : rest) =
        case action of
            ControlChange _ _ -> go held rest
            NoteOn key velocity -> do
                let noteId = fromIntegral index + 1
                send index frame channel noteId 1 key velocity
                go (Map.alter (Just . maybe (Seq.singleton noteId) (Seq.|> noteId)) (channel, key) held) rest
            NoteOff key -> do
                let address = (channel, key)
                    queue = Map.findWithDefault Seq.empty address held
                case Seq.viewl queue of
                    Seq.EmptyL -> do
                        send index frame channel 0 0 key 0
                        go held rest
                    noteId Seq.:< remaining -> do
                        send index frame channel noteId 0 key 0
                        let next = if Seq.null remaining
                                then Map.delete address held
                                else Map.insert address remaining held
                        go next rest
    send index frame channel noteId kind key velocity =
        cEvent material index frame (fromIntegral (channel - 1)) noteId kind
            (fromIntegral key) (fromIntegral velocity)

validate :: RenderSettings -> Music -> Effects -> [Int] -> Either RenderError Int
validate settings music effects blocks = do
    validateRate "sampleRate" rate
    check "voiceCount" (voiceCount settings > 0)
    check "effectVoiceCount" (effectVoiceCount settings > 0)
    forM_ (musicChannels music) $ \channel -> do
        validateInstrument rate (channelInstrument channel)
        forM_ (channelGroup channel) $ \group ->
            check "channelGroup" (group >= 1 && group <= length (musicGroups music))
        named "" (checkPlace (channelLevel channel) (channelPan channel))
        forM_ (channelChoke channel) $ \choke -> check "channelChoke" (choke >= 1)
    forM_ (musicGroups music) $ \group -> do
        named "" (checkGroup group)
        forM_ (groupCompressor group) (named "groupCompressor." . checkCompressor (Just rate))
        forM_ (groupReverb group) (named "" . checkReverb)
    forM_ (musicCompressor (musicBus music)) (named "musicCompressor." . checkCompressor (Just rate))
    named "" (checkMusicBus (Just rate) (musicBus music))
    _ <- foldM validateEvent 0 (musicEvents music)
    forM_ (effectsList effects) (validateEffect rate)
    range "effectsLevel" 0 4 (effectsLevel effects)
    _ <- foldM validateTrigger 0 (effectTriggers effects)
    foldM addBlock 0 blocks
  where
    rate = sampleRate settings
    channels = length (musicChannels music)
    effectCount = length (effectsList effects)
    validateTrigger previous trigger = do
        check "triggerFrame (out of order)" (triggerFrame trigger >= previous)
        check "triggerEffect" (triggerEffect trigger >= 1 && triggerEffect trigger <= effectCount)
        range "placementLevel" 0 1 (placementLevel (triggerPlacement trigger))
        range "placementPan" (-1) 1 (placementPan (triggerPlacement trigger))
        pure (triggerFrame trigger)
    validateEvent previous event = do
        check "eventFrame (out of order)" (eventFrame event >= previous)
        check "eventChannel" (eventChannel event >= 1 && eventChannel event <= channels)
        case eventAction event of
            NoteOn key velocity -> do
                check "key" (key >= 0 && key <= 127)
                check "velocity" (velocity >= 0 && velocity <= 127)
            NoteOff key -> check "key" (key >= 0 && key <= 127)
            ControlChange controller value -> do
                check "controller" (controller >= 0 && controller <= 127)
                check "value" (value >= 0 && value <= 127)
        pure (eventFrame event)
    addBlock total frames = do
        check "block length" (frames > 0 && frames <= maxFrames - total)
        pure (total + frames)
    maxFrames = maxBound `div` (2 * sizeOf (undefined :: CFloat))

validateEffect :: Int -> Effect -> Either RenderError ()
validateEffect rate effect = do
    check "effectInstruments (none)" (not (null (effectInstruments effect)))
    forM_ (effectInstruments effect) (validateInstrument rate)
    check "effectKey" (inMidi (effectKey effect))
    check "effectVelocity" (inMidi (effectVelocity effect))
    check "effectInstruments (no source at effectKey and effectVelocity)" (all hasSource (effectInstruments effect))
    validateTime rate "effectHoldMs" (effectHoldMs effect)
    range "effectLevel" 0 1 (effectLevel effect)
    range "effectPitchVariationCents" 0 1200 (effectPitchVariationCents effect)
    range "effectLevelVariationDb" 0 60 (effectLevelVariationDb effect)
    forM_ (effectLimit effect) $ \limit -> check "effectLimit" (limit >= 1)
  where
    inMidi value = value >= 0 && value <= 127
    hasSource instrument = not (null (oscillators instrument) && null (noises instrument))
        || any plays (instrumentSamples instrument)
    plays sample = effectKey effect `inside` sampleKeys sample && effectVelocity effect `inside` sampleVelocities sample
    inside value (lowest, highest) = value >= lowest && value <= highest

validateInstrument :: Int -> Instrument -> Either RenderError ()
validateInstrument rate instrument = do
    forM_ (oscillators instrument) (named "" . checkOscillator (Just rate))
    forM_ (noises instrument) (named "" . checkNoise)
    forM_ (instrumentSamples instrument) $ \sample -> do
        check "sampleKey" (sampleKey sample >= 0 && sampleKey sample <= 127)
        named "" (checkSample sample >> checkTakes (sampleTakes sample))
        forM_ (sampleTakes sample) $ \take' -> do
            validateRate "recordingRate" (recordingRate take')
            check "recordingAudio (empty)" (not (Vector.null (recordingAudio take')))
            forM_ (sampleLoop sample) (named "" . checkLoopIn take')
    forM_ (instrumentFormants instrument) (named "" . checkFormant (Just rate))
    named "amplitudeEnvelope." (checkEnvelope (Just rate) (amplitudeEnvelope instrument))
    forM_ (ladderFilter instrument) $ \filt -> do
        named "" (checkFilter (Just rate) filt)
        named "filterEnvelope." (checkEnvelope (Just rate) (filterEnvelope filt))
    named "" (checkOutput instrument >> checkControls (Just rate) instrument)

named :: String -> Either Fault () -> Either RenderError ()
named prefix = first (RenderError . (prefix ++) . faultField)

validateRate :: String -> Int -> Either RenderError ()
validateRate field rate =
    check field (rate > 0 && toInteger rate <= toInteger (maxBound :: CUInt))

validateTime :: Int -> String -> Double -> Either RenderError ()
validateTime rate field ms = check field (validTime (Just rate) ms)

range :: String -> Double -> Double -> Double -> Either RenderError ()
range field lo hi value = check field (within lo hi value)

check :: String -> Bool -> Either RenderError ()
check field valid = unless valid (Left (RenderError field))
