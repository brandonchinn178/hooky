{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoFieldSelectors #-}

module Hooky.Run (
  RunOptions (..),
  runHooks,

  -- * Exported for testing
  chunkByTotalLength,
) where

import Control.Concurrent (threadDelay)
import Control.Monad (forM_, unless, when)
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Foldable qualified as Seq (toList)
import Data.IORef (atomicModifyIORef, newIORef, readIORef)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Lazy (Map)
import Data.Map.Lazy qualified as Map
import Data.Sequence qualified as Seq
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Text.IO qualified as Text
import Data.Text.Lazy (LazyText)
import Data.Text.Lazy qualified as LazyText
import Data.Text.Lazy.IO qualified as LazyText
import Data.Time (diffUTCTime, getCurrentTime)
import Data.Time qualified as Time
import GHC.Records (HasField (..))
import Hooky.Config (
  Config,
  HookConfig,
  PassFilesMode (..),
  RunMode (..),
 )
import Hooky.Config qualified as Config (Config (..))
import Hooky.Config qualified as GlobalConfig (GlobalConfig (..))
import Hooky.Config qualified as HookConfig (HookConfig (..))
import Hooky.Config qualified as RepoConfig (RepoConfig (..))
import Hooky.Error (HookyError, abort)
import Hooky.Internal.GitFile (GitFile, GitFileTarget (..), resolveGitFiles)
import Hooky.Internal.Messages qualified as Messages
import Hooky.Internal.Output (
  OutputFormat (..),
  renderHookInProgressBody,
  renderHookInProgressHeader,
  renderHookReport,
  renderHookSkipped,
 )
import Hooky.Internal.Temp (hookyTmpDir)
import Hooky.Utils.CSI qualified as CSI
import Hooky.Utils.Git (GitClient)
import Hooky.Utils.Glob (matchesGlobs)
import Hooky.Utils.OsPath qualified as OsPath
import Hooky.Utils.Process (renderShell)
import Hooky.Utils.Process qualified as Process
import Hooky.Utils.Term qualified as Term
import System.Console.Regions (
  ConsoleRegion,
  closeConsoleRegion,
  displayConsoleRegions,
  finishConsoleRegion,
  setConsoleRegion,
  withConsoleRegion,
 )
import System.Console.Regions qualified as Region (RegionLayout (..))
import System.Directory (findExecutable)
import System.Exit (ExitCode (..), exitFailure)
import System.File.OsPath qualified as OsPath
import System.IO qualified as IO
import System.OsPath (OsPath, (</>))
import System.Process (getCurrentPid)
import UnliftIO.Async (pooledMapConcurrentlyN, withAsync)
import UnliftIO.Exception (
  bracket,
  catchAny,
  displayException,
  fromEitherM,
  try,
 )
import UnliftIO.Temporary (withSystemTempFile)

{----- runHooks -----}

data RunOptions = RunOptions
  { mode :: RunMode
  , hooksToRun :: Maybe (Set Text)
  , fileTarget :: GitFileTarget
  , format :: OutputFormat
  , stash :: Bool
  }

instance HasField "autofix" RunOptions Bool where
  getField options =
    case options.mode of
      Mode_Fix
      Mode_FixAdd -> True
      Mode_Check -> False

runHooks :: GitClient -> Config -> RunOptions -> IO ()
runHooks git config options = do
  (if options.stash then withStash git options.mode else id) $ do
    files <- resolveGitFiles git options.fileTarget
    let hooks =
          [ resolveHook config options files hook
          | hook <- config.repo.hooks
          , maybe True (hook.name `Set.member`) options.hooksToRun
          ]
    let checkDiffs = initDiffChecker git options.mode
    results <- runHookCmds config checkDiffs options.format maxHooks hooks
    printSummary results
    when (any ((== HookFailed) . snd) results) $ do
      exitFailure
 where
  maxHooks =
    case options.mode of
      Mode_Check -> config.global.maxParallelHooks
      Mode_Fix
      Mode_FixAdd -> 1

withStash :: GitClient -> RunMode -> IO a -> IO a
withStash git mode = bracket' saveUntracked restoreUntracked . bracket' save restore
 where
  -- bracket where the result of 'before' is passed to 'after', but not the action
  bracket' before after = bracket before after . const

  -- Stash untracked files as well
  -- Treat untracked files as intent-to-add files so they're included in the
  -- stash, then unstage them afterwards
  saveUntracked = do
    untrackedFiles <- map Text.unpack <$> git.getLinesFrom ["ls-files", "--others", "--exclude-standard"]
    if null untrackedFiles
      then pure Nothing
      else do
        execWithFiles git ["add", "--intent-to-add"] untrackedFiles
        pure $ Just untrackedFiles
  restoreUntracked = \case
    Nothing -> pure ()
    Just untrackedFiles -> do
      execWithFiles git ["rm", "--cached"] untrackedFiles

  save = do
    -- Get a phantom commit that includes staged files
    tree <- git.query ["write-tree"]

    -- Check if .hooky.kdl is to be staged
    configDiff <- git.query ["diff-index", Text.unpack tree, "--", ".hooky.kdl"]
    unless (Text.null configDiff) $ do
      abort ".hooky.kdl has changes, stage it first"

    diff <-
      fromEitherM . git.run $
        [ "diff-index"
        , "--ignore-submodules"
        , "--binary"
        , "--no-color"
        , "--no-ext-diff"
        , Text.unpack tree
        , "--"
        ]
    if Text.null diff
      then do
        pure Nothing
      else do
        pid <- getCurrentPid
        date <- Time.formatTime Time.defaultTimeLocale "%Y%m%d" <$> Time.getCurrentTime
        let stashFile = hookyTmpDir </> OsPath.fromFilePath ("stash-" <> date <> "-" <> show pid)
        OsPath.writeFile' stashFile (Text.encodeUtf8 diff)
        Messages.info $ "Stashed changes to: " <> OsPath.toLazyText stashFile
        git.clearChanges
        itaFiles <- map Text.unpack <$> git.getLinesFrom ["diff", "--name-only", "--diff-filter=A"]
        unless (null itaFiles) $ do
          execWithFiles git ["rm", "--force"] itaFiles -- Remove intent-to-add files; persisted in the diff
        pure $ Just (stashFile, itaFiles)
  restore = \case
    Nothing -> pure ()
    Just (stashFile, itaFiles) -> do
      let runGitApply =
            git.exec . concat $
              [ ["apply", "--whitespace=nowarn", OsPath.toFilePath stashFile]
              , case mode of
                  Mode_FixAdd -> ["--3way"]
                  _ -> ["--quiet"]
              ]
      try runGitApply >>= \case
        Right _ -> do
          Messages.info $ "Restored changes from: " <> OsPath.toLazyText stashFile
        Left (_ :: HookyError) -> do
          case mode of
            Mode_Check
            Mode_Fix -> do
                Messages.log . LazyText.unlines $
                  [ "Stashed changes conflicted with hook modifications."
                  , "Run `hooky fix` manually and `git add` the desired changes."
                  , "Rolling back changes for now..."
                  ]
                git.clearChanges
                runGitApply
                pure () -- no need to explicitly fail, since hooks should have failed
            Mode_FixAdd -> do
              Messages.log . LazyText.unlines $
                [ "Stashed changes conflicted with fixed changes."
                , "Fix conflicts after git finishes the commit."
                ]
      -- Re-apply intent-to-add state
      unless (null itaFiles) $ do
        execWithFiles git ["add", "--intent-to-add"] itaFiles

{----- Chunked git file arguments -----}

-- | Run a git command with the given files as pathspec arguments, splitting
-- the files across multiple invocations so that no single invocation's
-- argument list grows large enough to hit the OS limit
-- (@Argument list too long@), e.g. when stashing a large untracked
-- @node_modules@ directory.
execWithFiles :: GitClient -> [String] -> [FilePath] -> IO ()
execWithFiles git args files =
  forM_ (chunkByTotalLength maxChunkLength files) $ \chunk ->
    git.exec $ args <> ["--"] <> chunk
 where
  -- Well below the smallest common ARG_MAX (256 KiB on macOS), leaving
  -- room for the environment and for multi-byte characters in paths.
  maxChunkLength = 32768

-- | Split a list into chunks whose elements' total length (plus one
-- separator per element) does not exceed the given budget. A single
-- element longer than the budget forms a chunk by itself. The order and
-- contents of the list are preserved.
chunkByTotalLength :: Int -> [String] -> [[String]]
chunkByTotalLength _ [] = []
chunkByTotalLength budget (x : xs) =
  let (chunk, rest) = takeChunk (length x) [x] xs
   in reverse chunk : chunkByTotalLength budget rest
 where
  takeChunk _ acc [] = (acc, [])
  takeChunk total acc (y : ys)
    | total + 1 + length y <= budget = takeChunk (total + 1 + length y) (y : acc) ys
    | otherwise = (acc, y : ys)

runHookCmds :: Config -> DiffChecker -> OutputFormat -> Int -> [HookCmd] -> IO [(Text, HookResult)]
runHookCmds config checkDiffs format maxHooks = displayConsoleRegions . pooledMapConcurrentlyN maxHooks run
 where
  run hook
    | null hook.files || hook.isSkip = do
        when (shouldShowResult format HookSkipped) $ do
          LazyText.putStrLn $ renderHookSkipped hook.name
        pure (hook.name, HookSkipped)
    | otherwise =
        withConsoleRegion Region.Linear $ \headerRegion ->
          withConsoleRegion (Region.InLine headerRegion) $ \outputRegion ->
            withAsync (renderHookHeaderAnimated headerRegion hook.name) $ \_ -> do
              hookOutput <- initHookOutput config.global.maxOutputLines $ \buf ->
                setConsoleRegion outputRegion $ renderHookInProgressBody buf
              hookOutput.log $
                "Running: " <> (LazyText.fromStrict . renderShell . NonEmpty.toList) hook.args
              (result, duration) <- withDuration $ runHook checkDiffs hookOutput hook
              when (shouldShowResult format result) $ do
                hookStdout <- hookOutput.getLines
                let output = if shouldShowStdout format result then hookStdout else []
                finishConsoleRegion headerRegion $ renderHookReport hook.name result.label output duration
                closeConsoleRegion outputRegion
              pure (hook.name, result)
  withDuration action = do
    start <- getCurrentTime
    a <- action
    end <- getCurrentTime
    pure (a, LazyText.show $ end `diffUTCTime` start)

renderHookHeaderAnimated :: ConsoleRegion -> Text -> IO ()
renderHookHeaderAnimated region name = go 0
 where
  animationFPS = 12 :: Int
  go t = do
    setConsoleRegion region $ renderHookInProgressHeader name t
    threadDelay (1000000 `div` animationFPS)
    go (t + 1)

{----- HookCmd -----}

data HookCmd = HookCmd
  { name :: Text
  , args :: NonEmpty Text
  , passFiles :: PassFilesMode
  , files :: Map OsPath GitFile
  , isSkip :: Bool
  }
  deriving (Show)

resolveHook :: Config -> RunOptions -> Map OsPath GitFile -> HookConfig -> HookCmd
resolveHook config options files hookConfig =
  HookCmd
    { name = hookConfig.name
    , args =
        if options.autofix
          then hookConfig.cmdArgs `NonEmpty.appendList` hookConfig.fixArgs
          else hookConfig.cmdArgs `NonEmpty.appendList` hookConfig.checkArgs
    , passFiles = hookConfig.passFiles
    , files = Map.filterWithKey isIncluded files
    , isSkip = hookConfig.name `Set.member` config.skippedHooks
    }
 where
  isIncluded path _ =
    matchesGlobs
      (config.repo.fileGlobs <> hookConfig.fileGlobs)
      (OsPath.toText path)

runHook :: DiffChecker -> HookOutput -> HookCmd -> IO HookResult
runHook checkDiffs hookOutput hook = checkDiffs hookOutput $ do
  code <-
    case hook.passFiles of
      PassFiles_None -> run hook.args
      PassFiles_XArgs -> runXargs [] hook.args
      PassFiles_XArgsParallel -> runXargs ["-P0"] hook.args
      PassFiles_File ->
        withSystemTempFile ("hooky." <> Text.unpack hook.name <> ".XXXXX") $ \fp h -> do
          forM_ hook.files $ \file -> Text.hPutStrLn h $ OsPath.toText file.path
          IO.hClose h
          run $ hook.args `NonEmpty.appendList` [Text.pack $ '@' : fp]
  pure $
    case code of
      ExitSuccess -> HookPassed
      ExitFailure _ -> HookFailed
 where
  run (cmd NonEmpty.:| args) =
    runProc cmd args ""
  runXargs xargsArgs cmdArgs =
    runProc "xargs" (["-0"] <> xargsArgs <> NonEmpty.toList cmdArgs) $
      LazyByteString.fromStrict . Text.encodeUtf8 $
        Text.concat [OsPath.toText path <> "\NUL" | path <- Map.keys hook.files]
  runProc cmd args stdin =
    (`catchAny` onProcError)
      $ Process.run
        . Process.streamOutput hookOutput.onLine
        . Process.setStderr Process.StreamStdout
        . Process.setStdin stdin
      $ Process.new (OsPath.fromText cmd) (map OsPath.fromText args)
  onProcError e = do
    -- See if it failed due to executable not being found
    let hookCmd = NonEmpty.head hook.args
    findExecutable (Text.unpack hookCmd) >>= \case
      Just _ -> pure ()
      Nothing -> abort $ "Executable does not exist: " <> hookCmd

    -- If the exception is unrecognized, just dump it to output
    abort . Text.unlines $
      [ "Failed to execute command: " <> renderShell (NonEmpty.toList hook.args)
      , Text.pack $ displayException e
      ]

{----- HookResult -----}

data HookResult = HookPassed | HookFailed | HookSkipped
  deriving (Show, Eq)

printSummary :: [(Text, HookResult)] -> IO ()
printSummary results
  | null results = pure ()
  | otherwise = do
      render HookPassed ("passed " <> Term.green "✔")
      render HookFailed ("failed " <> Term.red "✘")
      render HookSkipped ("skipped " <> Term.yellow "≫")
 where
  render status label = do
    let count = length $ filter ((== status) . snd) results
    when (count > 0) $ do
      LazyText.putStrLn . LazyText.unwords $
        [ LazyText.show count
        , if count == 1 then "hook" else "hooks"
        , label
        ]

instance HasField "label" HookResult LazyText where
  getField = \case
    HookFailed -> Term.redBG "FAIL"
    HookPassed -> Term.greenBG "PASS"
    HookSkipped -> Term.yellowBG "SKIP"

shouldShowResult :: OutputFormat -> HookResult -> Bool
shouldShowResult format = \case
  HookFailed -> format >= Format_Minimal
  HookPassed -> format >= Format_Full
  HookSkipped -> format >= Format_Full

shouldShowStdout :: OutputFormat -> HookResult -> Bool
shouldShowStdout format = \case
  HookFailed -> format >= Format_Minimal
  HookPassed -> format >= Format_Verbose
  HookSkipped -> format >= Format_Verbose

{----- HookOutput -----}

data HookOutput = HookOutput
  { onLine :: Text -> IO ()
  , log :: LazyText -> IO ()
  , getLines :: IO [LazyText]
  }

initHookOutput :: Int -> ([LazyText] -> IO ()) -> IO HookOutput
initHookOutput maxOutputLines renderBuf = do
  outputRef <- newIORef ([], Seq.empty)
  let onLine lineRaw = do
        let line = CSI.stripWith CSI.keepColor lineRaw
        progressLines <-
          atomicModifyIORef outputRef $ \(prev, buf) ->
            let buf' = (if Seq.length buf == maxOutputLines then Seq.drop 1 buf else buf) Seq.|> line
             in ((line : prev, buf'), Seq.toList buf')
        renderBuf progressLines
  pure
    HookOutput
      { onLine = onLine . LazyText.fromStrict
      , log = mapM_ (onLine . Term.yellow) . LazyText.lines . Messages.render
      , getLines = reverse . fst <$> readIORef outputRef
      }

{----- DiffChecker -----}

type DiffChecker = HookOutput -> IO HookResult -> IO HookResult

initDiffChecker :: GitClient -> RunMode -> DiffChecker
initDiffChecker git mode = \hookOutput action -> do
  before <- git.getDiff
  result <- action
  after <- git.getDiff
  case mode of
    _ | before == after -> do
      pure result
    Mode_Check -> do
      hookOutput.log . LazyText.unlines $
        [ "Files were unexpectedly modified."
        , "Running hooks with --mode=check should NOT modify files, since hooks are run in"
        , "parallel. Fix the commands in the hooky config to only modify files with"
        , "`fix_args`."
        ]
      pure HookFailed
    Mode_Fix -> do
      hookOutput.log "Files were modified. Run `git add` to stage the changes."
      pure HookFailed
    Mode_FixAdd -> do
      modifiedFiles <- resolveGitFiles git FilesModified
      execWithFiles git ["add"] [OsPath.toFilePath path | path <- Map.keys modifiedFiles]
      pure result
