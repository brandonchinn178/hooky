{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE NoFieldSelectors #-}

module Hooky.Utils.Git (
  GitClient (..),
  initGitClient,
) where

import Control.Monad (void)
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import GHC.Records (HasField (..))
import Hooky.Error (HookyError (..))
import Hooky.Utils.OsPath qualified as OsPath
import Hooky.Utils.Process (Process)
import Hooky.Utils.Process qualified as Process
import Hooky.Utils.Text qualified as Text
import System.Exit (ExitCode)
import System.OsPath (OsPath, osp)
import UnliftIO.Exception (fromEitherM)

data GitClient = GitClient
  { repo :: OsPath
  }

-- | Initialize a git client at the current directory.
initGitClient :: IO GitClient
initGitClient = do
  let cwdClient =
        GitClient
          { repo = [osp|.|]
          }
  repo <- cwdClient.query ["rev-parse", "--show-toplevel"]
  pure
    GitClient
      { repo = OsPath.fromText repo
      }

instance HasField "proc" GitClient ([String] -> Process ExitCode) where
  getField git args =
    Process.new [osp|git|] . concat $
      [ [[osp|-C|], git.repo]
      , map OsPath.fromFilePath args
      ]
instance HasField "run" GitClient ([String] -> IO (Either HookyError Text)) where
  getField git args = Process.run . Process.getOutput $ git.proc args
instance HasField "exec" GitClient ([String] -> IO ()) where
  getField git args = void . fromEitherM $ git.run args
-- | Run a git command with the given files as pathspec arguments via
-- @xargs@, so a large file list (e.g. a big untracked @node_modules@)
-- does not exceed the OS argument-list limit. Files are passed
-- NUL-separated on stdin.
instance HasField "xargsExec" GitClient ([String] -> [String] -> IO ()) where
  getField git args files
    | null files = pure ()
    | otherwise =
        void . fromEitherM . Process.run . Process.getOutput . Process.setStdin stdin $
          Process.wrap [osp|xargs|] [[osp|-0|]] (git.proc (args <> ["--"]))
   where
    stdin =
      LazyByteString.fromStrict . Text.encodeUtf8 $
        Text.concat [Text.pack file <> "\NUL" | file <- files]

instance HasField "query" GitClient ([String] -> IO Text) where
  getField git args = fmap Text.strip . fromEitherM $ git.run args

instance HasField "getPath" GitClient (OsPath -> IO OsPath) where
  getField git path = OsPath.fromText <$> git.query ["rev-parse", "--git-path", OsPath.toFilePath path]
instance HasField "getDiff" GitClient (IO Text) where
  getField git = git.query ["diff", "--no-ext-diff", "--no-textconv", "--ignore-submodules"]
instance HasField "clearChanges" GitClient (IO ()) where
  getField git = git.exec ["checkout", "--no-recurse-submodules", "--", "."]

-- | Get lines from the output of a git command that accepts "-z"
instance HasField "getLinesFrom" GitClient ([String] -> IO [Text]) where
  getField git args = Text.splitNULs <$> git.query (args <> ["-z"])
