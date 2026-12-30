{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE NoFieldSelectors #-}

module Hooky.TestUtils.Hooky (
  HookyExe (..),

  -- * HookyProc
  HookyProc,
  run,
  runWith,
  args,
  env,
  teeOutput,
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Hooky.Utils.CSI qualified as CSI
import Skeletest
import System.Directory (findExecutable)
import System.Environment (getEnvironment)
import System.Exit (ExitCode)
import System.IO qualified as IO
import System.Process qualified as Process

newtype HookyExe = HookyExe FilePath

instance Fixture HookyExe where
  fixtureScope = PerSessionFixture
  fixtureAction = do
    exe <- findExe
    pure $ noCleanup (HookyExe exe)
   where
    findExe =
      findExecutable "hooky"
        >>= maybe (error "Could not find hooky executable") pure

data HookyProc a = HookyProc
  { args :: [String]
  , env :: [(String, String)]
  , run :: Process.CreateProcess -> IO a
  }

run :: [String] -> IO ExitCode
run = runWith . args

runWith :: (HookyProc ExitCode -> HookyProc a) -> IO a
runWith f = do
  HookyExe hooky <- getFixture
  let p = f emptyProc
  env' <-
    if null p.env
      then pure Nothing
      else do
        env_ <- getEnvironment
        let overridden = map fst p.env
        pure . Just $ filter ((`notElem` overridden) . fst) env_ ++ p.env
  p.run (Process.proc hooky p.args){Process.env = env'}
 where
  emptyProc =
    HookyProc
      { args = []
      , env = []
      , run = flip Process.withCreateProcess $ \_ _ _ -> Process.waitForProcess
      }

args :: [String] -> HookyProc a -> HookyProc a
args as p = p{args = as}

env :: String -> String -> HookyProc a -> HookyProc a
env k v p = p{env = (k, v) : p.env}

teeOutput :: HookyProc a -> HookyProc (ExitCode, Text, Text)
teeOutput p = p{run = runGetOutput}
 where
  runGetOutput cp = do
    (code, stdoutS, stderrS) <- Process.readCreateProcessWithExitCode cp ""
    let (stdout, stderr) = (Text.pack stdoutS, Text.pack stderrS)
    Text.hPutStrLn IO.stdout stdout
    Text.hPutStrLn IO.stderr stderr
    pure (code, CSI.strip stdout, CSI.strip stderr)
