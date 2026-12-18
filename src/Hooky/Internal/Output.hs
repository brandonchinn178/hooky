{-# LANGUAGE OverloadedStrings #-}

module Hooky.Internal.Output (
  -- * Outputs for running hooks
  renderHookInProgressHeader,
  renderHookInProgressBody,
  renderHookReport,

  -- * Format
  OutputFormat (..),
  allOutputFormats,
  parseOutputFormat,
  renderOutputFormat,
) where

import Data.Map qualified as Map
import Data.Text (Text)
import Data.Text.Lazy (LazyText)
import Data.Text.Lazy qualified as LazyText
import Hooky.Utils.Term qualified as Term

renderHookStatus :: Text -> LazyText -> LazyText
renderHookStatus name status =
  LazyText.concat
    [ status
    , " "
    , Term.bold $ LazyText.fromStrict name
    ]

renderHookInProgressHeader :: Text -> Int -> LazyText
renderHookInProgressHeader name time =
  LazyText.concat $
    [ start
    , " ["
    , LazyText.pack $ map getBarChar [0 .. totalWidth - 1]
    , "]\n"
    ]
 where
  totalWidth = 6 :: Int
  barWidth = 3 :: Int

  start = "╭─── " <> renderHookStatus name (Term.yellowBG "RUNNING")

  getBarChar i =
    if any (== i) . map (`mod` totalWidth) . map (time +) $ [0 .. barWidth - 1]
      then '='
      else ' '

renderHookInProgressBody :: [LazyText] -> LazyText
renderHookInProgressBody = LazyText.unlines . map ("│ " <>)

renderHookReport :: Text -> LazyText -> [LazyText] -> LazyText -> LazyText
renderHookReport name status output duration =
  LazyText.intercalate "\n" $
    (start <> "─── " <> renderHookStatus name status <> durationSuffix)
      : body
 where
  start = if null output then "◈" else "╭"
  -- An empty duration means "no duration to show" (skipped hooks never ran
  -- their tool, so the measured time is only hooky's own overhead).
  durationSuffix =
    if LazyText.null duration
      then ""
      else " " <> Term.gray ("(duration: " <> duration <> ")")
  body = map ("│ " <>) output <> ["◈"]

{----- OutputFormat -----}

data OutputFormat = Format_Minimal | Format_Full | Format_Verbose
  deriving (Show, Eq, Ord, Enum, Bounded)

allOutputFormats :: [OutputFormat]
allOutputFormats = [minBound .. maxBound]

parseOutputFormat :: Text -> Maybe OutputFormat
parseOutputFormat = flip Map.lookup x
 where
  x = Map.fromList [(renderOutputFormat m, m) | m <- allOutputFormats]

renderOutputFormat :: OutputFormat -> Text
renderOutputFormat = \case
  Format_Minimal -> "minimal"
  Format_Full -> "full"
  Format_Verbose -> "verbose"
