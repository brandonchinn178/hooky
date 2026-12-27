{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Hooky.RunSpec (spec) where

import Data.Default (def)
import Hooky.Config (RunMode (..))
import Hooky.Config qualified as RepoConfig (RepoConfig (..))
import Hooky.Internal.GitFile (GitFileTarget (..), GitFileTargetArg (..))
import Hooky.Internal.Output (OutputFormat (..))
import Hooky.Run (RunOptions (..), chunkByTotalLength, runHooks)
import Hooky.TestUtils.Config (toConfig, toHookConfig)
import Hooky.TestUtils.Git (withGitRepo)
import Skeletest
import Skeletest.Predicate qualified as P
import System.OsPath (osp)

spec :: Spec
spec = do
  describe "chunkByTotalLength" $ do
    it "returns no chunks for an empty list" $ do
      chunkByTotalLength 10 [] `shouldBe` []
    it "keeps files in one chunk when they fit in the budget" $ do
      chunkByTotalLength 10 ["aaa", "bbb", "cc"] `shouldBe` [["aaa", "bbb", "cc"]]
    it "splits files into chunks bounded by the budget" $ do
      chunkByTotalLength 7 ["aaa", "bbb", "ccc", "ddd"]
        `shouldBe` [["aaa", "bbb"], ["ccc", "ddd"]]
    it "puts a file longer than the budget in its own chunk" $ do
      chunkByTotalLength 3 ["a", "longer-than-budget", "b"]
        `shouldBe` [["a"], ["longer-than-budget"], ["b"]]
    it "preserves order and contents for a large number of files" $ do
      let files =
            [ "node_modules/pkg" <> show i <> "/index.js"
            | i <- [1 .. 20000 :: Int]
            ]
          chunks = chunkByTotalLength 32768 files
      concat chunks `shouldBe` files
      all (\chunk -> sum (map ((+ 1) . length) chunk) <= 32769) chunks
        `shouldBe` True
      (length chunks > 1) `shouldBe` True
  describe "runHooks" $ do
    it "strips control characters except color" $ do
      withGitRepo $ \git -> do
        let config =
              toConfig
                def
                  { RepoConfig.hooks =
                      [ toHookConfig "colorful" $
                          [ "bash"
                          , "-c"
                          , "printf '\\e[31mThis is red\\e[0m'"
                          ]
                      , toHookConfig "clear-initial" $
                          [ "bash"
                          , "-c"
                          , "printf 'Before\\r\\e[2KAfter'"
                          ]
                      ]
                  }
        writeFile "README" ""
        runHooks git.client config runOptions
        stdout <- (.getStdout) =<< getFixture @FixtureCapturedOutput
        stdout `shouldSatisfy` P.hasInfix "│ \ESC[31mThis is red\ESC[0m"
        stdout `shouldSatisfy` P.hasInfix "│ BeforeAfter"

runOptions :: RunOptions
runOptions =
  RunOptions
    { mode = Mode_Check
    , hooksToRun = Nothing
    , fileTarget = FilesGiven [FileArg [osp|.|]]
    , format = Format_Verbose
    , stash = False
    }
