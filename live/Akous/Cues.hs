-- | Holding what effects need while they play.
module Akous.Cues (withCues) where

import Control.Exception (bracket, onException)

-- | Hold each effect, and then make the voices and a cue in them for each effect. However it
-- ends, the voices are freed first, since they may still play the cues. Then come the
-- cues, and then the effects that the cues are for.
withCues
    :: (effect -> (prepared -> IO result) -> IO result)
    -> IO voices -> (voices -> IO ())
    -> (voices -> prepared -> IO cue) -> (cue -> IO ())
    -> [effect] -> (voices -> [cue] -> IO result) -> IO result
withCues holding makeVoices freeVoices makeCue freeCue effects act = hold [] effects
  where
    hold held (effect : rest) = holding effect $ \prepared -> hold (prepared : held) rest
    hold held [] = bracket (make (reverse held)) free (uncurry act)
    make prepared = do
        voices <- makeVoices
        cues <- makeCues voices [] prepared
        pure (voices, cues)
    makeCues _ made [] = pure (reverse made)
    makeCues voices made (prepared : rest) = do
        cue <- makeCue voices prepared `onException` free (voices, reverse made)
        makeCues voices (cue : made) rest
    free (voices, cues) = freeVoices voices >> mapM_ freeCue cues
