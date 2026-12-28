module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Monad (when)
import Data.Aeson (eitherDecodeFileStrict', encode)
import qualified Data.ByteString.Lazy as LBS
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Time (getCurrentTime)
import Network.HTTP.Client (Manager, newManager)
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Plether.Pyth.MacroExport
  ( MacroExportManifest (..)
  , MacroWindowAuditEntry (..)
  , MacroWindowExportResult (..)
  , MacroWindowRequest (..)
  , buildMacroAuditReport
  , candidateOutputFilename
  , compareWindowArchives
  , fetchStrictMacroWindow
  )
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Environment (getArgs, lookupEnv)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Text.Read (readMaybe)

data AuditOptions = AuditOptions
  { aoManifestPath :: FilePath
  , aoReportOut :: Maybe FilePath
  , aoDelayMs :: Int
  }
  deriving stock (Show)

data ExportOptions = ExportOptions
  { eoManifestPath :: FilePath
  , eoOutDir :: FilePath
  , eoReportOut :: Maybe FilePath
  , eoDelayMs :: Int
  , eoAllowPartial :: Bool
  , eoForce :: Bool
  }
  deriving stock (Show)

data VerifyOverlapOptions = VerifyOverlapOptions
  { vooReferencePath :: FilePath
  , vooReconstructedPath :: FilePath
  }
  deriving stock (Show)

data CliCommand
  = CmdAudit AuditOptions
  | CmdExport ExportOptions
  | CmdVerifyOverlap VerifyOverlapOptions
  deriving stock (Show)

main :: IO ()
main = do
  args <- getArgs
  case parseArgs args of
    Left err -> do
      hPutStrLn stderr err
      hPutStrLn stderr usageText
      exitFailure
    Right cmd -> runCommand cmd

runCommand :: CliCommand -> IO ()
runCommand (CmdVerifyOverlap VerifyOverlapOptions {..}) = do
  refRes <- eitherDecodeFileStrict' vooReferencePath
  reconRes <- eitherDecodeFileStrict' vooReconstructedPath
  case (refRes, reconRes) of
    (Left err, _) -> die $ "Failed to decode reference archive " <> vooReferencePath <> ": " <> err
    (_, Left err) -> die $ "Failed to decode reconstructed archive " <> vooReconstructedPath <> ": " <> err
    (Right refArchive, Right reconArchive) ->
      case compareWindowArchives refArchive reconArchive of
        Left err -> die $ T.unpack err
        Right comparison ->
          LBS.putStr (encode comparison <> "\n")

runCommand (CmdAudit AuditOptions {..}) = do
  (historyUrl, apiKey) <- loadPythExportEnv
  manifest <- loadManifest aoManifestPath
  manager <- newManager tlsManagerSettings
  now <- getCurrentTime
  entries <- runRequests manager historyUrl apiKey (memChainId manifest) aoDelayMs (memRequests manifest) Nothing False False
  let report = buildMacroAuditReport now entries
      payload = encode report <> "\n"
  case aoReportOut of
    Just outPath -> do
      LBS.writeFile outPath payload
      TIO.putStrLn $ "Wrote 6-feed Pyth coverage audit report to " <> T.pack outPath
    Nothing ->
      LBS.putStr payload

runCommand (CmdExport ExportOptions {..}) = do
  (historyUrl, apiKey) <- loadPythExportEnv
  manifest <- loadManifest eoManifestPath
  createDirectoryIfMissing True eoOutDir
  manager <- newManager tlsManagerSettings
  now <- getCurrentTime
  entries <-
    runRequests
      manager
      historyUrl
      apiKey
      (memChainId manifest)
      eoDelayMs
      (memRequests manifest)
      (Just eoOutDir)
      eoAllowPartial
      eoForce
  let report = buildMacroAuditReport now entries
      payload = encode report <> "\n"
  case eoReportOut of
    Just outPath -> do
      LBS.writeFile outPath payload
      TIO.putStrLn $ "Wrote export coverage report to " <> T.pack outPath
    Nothing ->
      LBS.putStr payload

runRequests
  :: Manager
  -> Text
  -> Maybe Text
  -> Integer
  -> Int
  -> [MacroWindowRequest]
  -> Maybe FilePath
  -> Bool
  -> Bool
  -> IO [MacroWindowAuditEntry]
runRequests _ _ _ _ _ [] _ _ _ = pure []
runRequests manager historyUrl apiKey chainId delayMs (req : rest) maybeOutDir allowPartial forceOverwrite = do
  collectedAt <- getCurrentTime
  res <- fetchStrictMacroWindow manager historyUrl apiKey chainId collectedAt req
  entry <- case res of
    Left err ->
      pure
        MacroWindowAuditEntry
          { mwaeSlug = mwrSlug req
          , mwaeWindowPart = mwrWindowPart req
          , mwaeEffectiveAt = mwrEffectiveAt req
          , mwaeWindowStart = mwrWindowStart req
          , mwaeWindowEnd = mwrWindowEnd req
          , mwaeExpectedMinutes = fromInteger ((mwrWindowEnd req - mwrWindowStart req) `div` 60)
          , mwaeCompleteMinutes = 0
          , mwaeMissingOffsets = []
          , mwaeComplete = False
          , mwaeFetchError = Just err
          , mwaePerFeed = []
          }
    Right MacroWindowExportResult {..} -> do
      case maybeOutDir of
        Nothing -> pure mwerAudit
        Just outDir
          | not (mwaeComplete mwerAudit) && not allowPartial -> do
              hPutStrLn stderr $
                "Skipping partial window "
                  <> T.unpack (mwrSlug req)
                  <> " ("
                  <> show (mwaeCompleteMinutes mwerAudit)
                  <> "/"
                  <> show (mwaeExpectedMinutes mwerAudit)
                  <> " minutes; pass --allow-partial to emit)"
              pure mwerAudit
          | otherwise -> do
              let targetPath = outDir <> "/" <> candidateOutputFilename req
              exists <- doesFileExist targetPath
              if exists && not forceOverwrite
                then
                  die $
                    "Refusing to overwrite existing file "
                      <> targetPath
                      <> " (pass --force to overwrite a candidate file)."
                else do
                  LBS.writeFile targetPath (encode mwerArchive <> "\n")
                  pure mwerAudit
  when (not (null rest) && delayMs > 0) $
    threadDelay (delayMs * 1_000)
  (entry :) <$> runRequests manager historyUrl apiKey chainId delayMs rest maybeOutDir allowPartial forceOverwrite

loadManifest :: FilePath -> IO MacroExportManifest
loadManifest path = do
  decoded <- eitherDecodeFileStrict' path
  case decoded of
    Left err -> die $ "Failed to decode manifest " <> path <> ": " <> err
    Right manifest -> pure manifest

loadPythExportEnv :: IO (Text, Maybe Text)
loadPythExportEnv = do
  historyUrl <- T.pack . fromMaybe "https://pyth.dourolabs.app/v1" <$> lookupEnv "PYTH_HISTORY_URL"
  maybeKey <- fmap (T.strip . T.pack) <$> lookupEnv "PYTH_API_KEY"
  case maybeKey of
    Just key | not (T.null key) -> pure (historyUrl, Just key)
    _ ->
      die
        "PYTH_API_KEY is required for live Pyth Pro History reads (entitled to all 6 FX basket feeds). Set PYTH_API_KEY in the environment and retry."

die :: String -> IO a
die msg = do
  hPutStrLn stderr msg
  exitFailure

usageText :: String
usageText =
  unlines
    [ "Usage:"
    , "  plether-macro-export audit --manifest <manifest.json> [--out <report.json>] [--delay-ms <2000>]"
    , "  plether-macro-export export --manifest <manifest.json> --out-dir <candidates-dir> [--report <report.json>] [--delay-ms <2000>] [--allow-partial] [--force]"
    , "  plether-macro-export verify-overlap --reference <published.json> --reconstructed <candidate.json>"
    ]

parseArgs :: [String] -> Either String CliCommand
parseArgs ("audit" : rest) = do
  (flags, _) <- parseFlags rest
  manifest <- requireFlag "manifest" flags
  delayMs <- parseDelayMs flags
  pure $
    CmdAudit
      AuditOptions
        { aoManifestPath = manifest
        , aoReportOut = lookup "out" flags
        , aoDelayMs = delayMs
        }
parseArgs ("export" : rest) = do
  (flags, switches) <- parseFlags rest
  manifest <- requireFlag "manifest" flags
  outDir <- requireFlag "out-dir" flags
  delayMs <- parseDelayMs flags
  pure $
    CmdExport
      ExportOptions
        { eoManifestPath = manifest
        , eoOutDir = outDir
        , eoReportOut = lookup "report" flags
        , eoDelayMs = delayMs
        , eoAllowPartial = "allow-partial" `elem` switches
        , eoForce = "force" `elem` switches
        }
parseArgs ("verify-overlap" : rest) = do
  (flags, _) <- parseFlags rest
  refPath <- requireFlag "reference" flags
  reconPath <- requireFlag "reconstructed" flags
  pure $
    CmdVerifyOverlap
      VerifyOverlapOptions
        { vooReferencePath = refPath
        , vooReconstructedPath = reconPath
        }
parseArgs _ = Left "Expected subcommand: audit, export, or verify-overlap"

parseDelayMs :: [(String, String)] -> Either String Int
parseDelayMs flags =
  case lookup "delay-ms" flags of
    Nothing -> Right 2000
    Just raw ->
      case readMaybe raw of
        Just n | n >= 0 -> Right n
        _ -> Left $ "Invalid --delay-ms value: " <> raw

requireFlag :: String -> [(String, String)] -> Either String String
requireFlag name flags =
  case lookup name flags of
    Just val | not (null val) -> Right val
    _ -> Left $ "Missing required flag --" <> name

parseFlags :: [String] -> Either String ([(String, String)], [String])
parseFlags [] = Right ([], [])
parseFlags ("--allow-partial" : rest) = do
  (flags, switches) <- parseFlags rest
  Right (flags, "allow-partial" : switches)
parseFlags ("--force" : rest) = do
  (flags, switches) <- parseFlags rest
  Right (flags, "force" : switches)
parseFlags (flag : val : rest)
  | Just name <- stripPrefixDash flag = do
      (flags, switches) <- parseFlags rest
      Right ((name, val) : flags, switches)
parseFlags (other : _) = Left $ "Unexpected argument: " <> other

stripPrefixDash :: String -> Maybe String
stripPrefixDash ('-' : '-' : name) | not (null name) = Just name
stripPrefixDash _ = Nothing
