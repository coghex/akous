-- | Performances that start at any place, pause and resume. The checks are in
-- @places.c@, for they use the core directly.
module Places (spec) where

import Akous
import Control.Monad (forM_)
import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CFloat (..), CInt (..), CSize (..))
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Ptr (Ptr, nullPtr)
import GHC.Float (castFloatToWord32)
import Test.Hspec

foreign import ccall unsafe "test_place_name" cName :: CSize -> IO CString
foreign import ccall safe "test_place" cCheck :: CSize -> IO CString
foreign import ccall safe "test_place_render" cRenders :: CSize -> Ptr CFloat -> IO CInt

-- The names of all checks, in order.
names :: IO [String]
names = from 0
  where
    from index = cName index >>= \name ->
        if name == nullPtr then pure [] else (:) <$> peekCString name <*> from (index + 1)

spec :: Spec
spec = do
    checks <- runIO names
    forM_ (zip [0 ..] checks) $ \(index, name) -> it name $ do
        problem <- cCheck index
        found <- if problem == nullPtr then pure "" else peekCString problem
        found `shouldBe` ""

    it "plays from the start exactly what render plays" $ do
        let frames = 4000
            instrument = Instrument [Oscillator Saw 8 4 0.7 (-0.5)] [Noise Pink 0.25] [] Nothing
                (Envelope 5 10 0.75 20) 0.2 0.9 0.1 Poly [] []
            music = Music [Channel instrument Nothing 1 0 Nothing] []
                [Event 0 1 (NoteOn 57 100), Event 700 1 (NoteOn 64 90), Event 1500 1 (NoteOff 57)]
                (MusicBus Nothing Nothing Nothing 0.5 1)
        expected <- render (RenderSettings 48000 8 1 9) music (Effects [] [] 1) [frames]
            >>= either (fail . show) (audioSamples . renderedAudio)
        actual <- allocaArray (2 * frames) $ \output -> do
            cRenders (fromIntegral frames) output `shouldReturn` 1
            map (\(CFloat value) -> value) <$> peekArray (2 * frames) output
        maximum expected `shouldSatisfy` (> 0.1)
        (map castFloatToWord32 actual == map castFloatToWord32 expected) `shouldBe` True
