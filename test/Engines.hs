-- | The engine, frame by frame. The checks are in @engine.c@, for they use it directly.
module Engines (spec) where

import Control.Monad (forM_)
import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CSize (..))
import Foreign.Ptr (nullPtr)
import Test.Hspec

foreign import ccall unsafe "test_engine_name" cName :: CSize -> IO CString
foreign import ccall safe "test_engine" cCheck :: CSize -> IO CString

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
