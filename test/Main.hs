module Main (main) where

import qualified Data.Text as T
import Test.Hspec

import Database.Persist.MSSQL

main :: IO ()
main = hspec $
  describe "rdbms" $
    it "is mssql" $
      T.unpack rdbms `shouldBe` "mssql"
