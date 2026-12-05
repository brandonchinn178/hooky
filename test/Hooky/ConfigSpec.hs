{-# LANGUAGE MultilineStrings #-}
{-# LANGUAGE OverloadedStrings #-}

module Hooky.ConfigSpec (spec) where

import Data.Default (def)
import Hooky.Config (parseGlobalConfig, parseRepoConfig)
import Hooky.Config qualified as GlobalConfig (GlobalConfig (..))
import Hooky.Config qualified as HookConfig (HookConfig (..))
import Hooky.Config qualified as RepoConfig (RepoConfig (..))
import Hooky.TestUtils.Config (toHookConfig)
import Hooky.Utils.Glob (toGlob)
import Skeletest
import Skeletest.Predicate qualified as P

spec :: Spec
spec = do
  defaultsSpec
  parallelismSpec
  globalSpec
  hookSpec
  lintRulesSpec

defaultsSpec :: Spec
defaultsSpec = do
  describe "defaults" $ do
    describe "files" $ do
      it "supports specifying as args" $ do
        let input =
              """
              defaults {
                files *.hs *.md
              }
              """
            expected =
              def
                { RepoConfig.fileGlobs = [toGlob "*.hs", toGlob "*.md"]
                }
        parseRepoConfig input `shouldBe` Right expected

      it "supports specifying as list" $ do
        let input =
              """
              defaults {
                files {
                  - *.hs
                  - *.md
                }
              }
              """
            expected =
              def
                { RepoConfig.fileGlobs = [toGlob "*.hs", toGlob "*.md"]
                }
        parseRepoConfig input `shouldBe` Right expected

parallelismSpec :: Spec
parallelismSpec = do
  describe "max_parallel_hooks" $ do
    it "defaults to no repository override" $ do
      parseRepoConfig "" `shouldBe` Right def

    it "parses a repository-wide override" $ do
      let expected = def{RepoConfig.maxParallelHooks = Just 1}
      parseRepoConfig "max_parallel_hooks 1" `shouldBe` Right expected

globalSpec :: Spec
globalSpec = do
  describe "global max_parallel_hooks" $ do
    it "parses the value from flags" $ do
      let expected = def{GlobalConfig.maxParallelHooks = 1}
      parseGlobalConfig "flags { --max-parallel-hooks 1 }" `shouldBe` Right expected

    it "keeps the legacy top-level spelling readable" $ do
      let expected = def{GlobalConfig.maxParallelHooks = 2}
      parseGlobalConfig "max_parallel_hooks 2" `shouldBe` Right expected

hookSpec :: Spec
hookSpec = do
  describe "defaults" $ do
    describe "files" $ do
      it "supports specifying as args" $ do
        let input =
              """
              hook myHook {
                command foo
                files *.hs *.md
              }
              """
            expected =
              def
                { RepoConfig.hooks =
                    [ (toHookConfig "myHook" ["foo"])
                        { HookConfig.fileGlobs = [toGlob "*.hs", toGlob "*.md"]
                        }
                    ]
                }
        parseRepoConfig input `shouldBe` Right expected

      it "supports specifying as list" $ do
        let input =
              """
              hook myHook {
                command foo
                files {
                  - *.hs
                  - *.md
                }
              }
              """
            expected =
              def
                { RepoConfig.hooks =
                    [ (toHookConfig "myHook" ["foo"])
                        { HookConfig.fileGlobs = [toGlob "*.hs", toGlob "*.md"]
                        }
                    ]
                }
        parseRepoConfig input `shouldBe` Right expected

lintRulesSpec :: Spec
lintRulesSpec = do
  describe "lint_rules" $ do
    describe "check_broken_symlinks" $ do
      supportsFiles "check_broken_symlinks"

    describe "check_case_conflict" $ do
      supportsFiles "check_case_conflict"

    describe "check_merge_conflict" $ do
      supportsFiles "check_merge_conflict"

    describe "end_of_file_fixer" $ do
      supportsFiles "end_of_file_fixer"

    describe "no_commit_to_branch" $ do
      doesntSupportFiles "no_commit_to_branch"

    describe "trailing_whitespace" $ do
      supportsFiles "trailing_whitespace"
 where
  supportsFiles rule = do
    it "supports specifying 'files' with args" $ do
      parseRepoConfig ("lint_rules { - " <> rule <> " { files *.txt; }; }")
        `shouldSatisfy` P.right P.anything

    it "supports specifying 'files' with list" $ do
      parseRepoConfig ("lint_rules { - " <> rule <> " { files { - *.txt; }; }; }")
        `shouldSatisfy` P.right P.anything

  doesntSupportFiles rule = do
    it "fails if 'files' specified" $ do
      parseRepoConfig ("lint_rules { - " <> rule <> " { files *.txt; }; }")
        `shouldSatisfy` P.left (P.hasInfix "'files' config is not supported for")
