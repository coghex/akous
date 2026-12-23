module Akous.RenderError
    ( RenderError (..)
    , allocationError
    ) where

import Control.Exception (Exception, throwIO)

-- | Invalid fields, a score too long to count in frames, failure to allocate the
-- prepared core, or an 'Akous.Akous' that is closed or not the right one.
newtype RenderError = RenderError String deriving (Eq, Show)
instance Exception RenderError

allocationError :: IO a
allocationError = throwIO (RenderError "core allocation failed")
