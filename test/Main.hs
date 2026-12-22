module Main (main) where

import Akous ()
import Test.Hspec (describe, hspec, it, shouldBe)

main :: IO ()
main = hspec $
    describe "test suite" $
        it "runs an example" $
            True `shouldBe` True
