{-# LANGUAGE OverloadedStrings #-}

-- | CLI invocation recipes and transcript evidence.
--
-- A 'Cli' recipe describes how to invoke an external CLI agent (hermes, kimi,
-- or any shell command). 'FreeAgent.Backend' owns execution and settlement.
module FreeAgent.Backend.Cli
  ( -- * Invocation recipe
    Cli (..),
    StderrPolicy (..),
    kimiCli,
    kimiCliWith,
    kimiTextWith,
    dshCli,
    hermesCli,
    parseSessionId,
    cleanCliOut,

    -- * Classification
    cliInterrupted,
    cliCeiling,

    -- * Transcript
    TranscriptOutcome (..),
    TranscriptRecord (..),
    encodeTranscriptLine,
  )
where

import Data.Char (chr, ord)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock (UTCTime)
import FreeAgent.Protocol (Protocol, defaultProtocol, protocolEmptyReply, scrubPresentationBullet)
import System.Exit (ExitCode (..))
import System.FilePath ((-<.>))

-- | Invocation recipe for a CLI agent.
--
-- Everything a session needs is plain data; there are no laws here beyond
-- what the CLI itself honours.
data Cli = Cli
  { -- | The executable (e.g. @"hermes"@, @"/bin/sh"@).
    cliCommand :: FilePath,
    -- | Full argv (excluding the command) for one query, given the prompt
    -- and any stored session id ('Nothing' = fresh session).
    cliArgv :: Text -> Maybe Text -> [String],
    -- | Stdin for the process, from the prompt ('const ""' for argv-only CLIs).
    cliStdin :: Text -> String,
    -- | Where the session id is persisted between calls.
    cliSessionFile :: FilePath,
    -- | Scrape a session id from CLI output.  @const Nothing@ for CLIs
    -- without sessions; no session file is then ever written.
    cliSessionId :: Text -> Maybe Text,
    -- | Is this (exit code, output) a stale-session response?
    cliStale :: ExitCode -> Text -> Bool,
    -- | Is this (exit code, output) a context-exhaustion response?
    -- Detected attempts are never retried — the window is full and
    -- each retry appends tokens to the same overfull session.
    cliExhausted :: ExitCode -> Text -> Bool,
    -- | Noise filter applied to output before it becomes a reply body.
    cliScrub :: Text -> Text,
    -- | What to do with the process's stderr channel.
    cliStderr :: StderrPolicy,
    -- | Optional tee: raw stderr appended to this log file on every call,
    -- regardless of the policy (interiority stays searchable, never
    -- silently dropped).
    cliStderrTee :: Maybe FilePath,
    -- | Optional JSON report containing @session_id@. The report is removed
    -- before each invocation and read afterwards; its id is appended only to
    -- the raw evidence, where 'cliSessionId' can recover it without exposing
    -- bookkeeping in the reply body.
    cliSessionReport :: Maybe FilePath
  }

-- | stderr routing for a CLI agent's output channels.
--
-- Precedent: @Muster.Connector@ posts @-- stdout --@ \/ @-- stderr --@
-- marked sections; 'StderrMark' is the in-body equivalent.
data StderrPolicy
  = -- | Discard stderr (use with 'cliStderrTee' to keep a log).
    StderrDrop
  | -- | Concatenate stdout and stderr (the historical behaviour).
    StderrMerge
  | -- | Append stderr after a @-- stderr --@ section marker.
    StderrMark
  deriving (Eq, Show)

-- | Recipe for the kimi CLI: @kimi -p \<prompt\> [-m \<model\>] [--provider \<provider\>] [-r \<sid\>]@,
-- text output.  kimi prints a plain-text resume hint line, so scraping and
-- scrubbing are line-oriented — no JSON needed.  Note: kimi exits 0 even
-- when the prompt fails (and @--auto@ cannot combine with @-p@), so stale
-- detection is output-based.
--
-- stderr (thinking / tool progress / notices) is dropped from the reply
-- but teed raw to @\<sessionFile\>.stderr.log@ — interiority stays
-- searchable, never silently dropped.
kimiCli :: Maybe Text -> Maybe Text -> FilePath -> Cli
kimiCli = kimiCliWith defaultProtocol

-- | Kimi recipe over an explicit reply-address and presentation vocabulary.
kimiCliWith :: Protocol -> Maybe Text -> Maybe Text -> FilePath -> Cli
kimiCliWith protocol model provider sessionFile =
  Cli
    { cliCommand = "kimi",
      cliArgv = \prompt mSid ->
        ["-p", T.unpack prompt]
          <> maybe [] (\m -> ["-m", T.unpack m]) model
          <> maybe [] (\p -> ["--provider", T.unpack p]) provider
          <> maybe [] (\sid -> ["-r", T.unpack sid]) mSid,
      cliStdin = const "",
      cliSessionFile = sessionFile,
      cliSessionId = kimiSessionId,
      cliStale = \_ out ->
        "Session \"" `T.isInfixOf` out && "not found" `T.isInfixOf` out,
      cliExhausted = \_ _ -> False,
      cliScrub = kimiTextWith protocol,
      cliStderr = StderrDrop,
      -- Interiority log: NAME.sid -> NAME.stderr.log
      cliStderrTee = Just (sessionFile -<.> "stderr.log"),
      cliSessionReport = Nothing
    }

-- | Scrape the @To resume this session: kimi -r \<id\>@ hint line.
kimiSessionId :: Text -> Maybe Text
kimiSessionId out =
  case filter ("To resume this session:" `T.isPrefixOf`) (T.lines out) of
    (l : _) -> listToMaybe (reverse (T.words l))
    [] -> Nothing

-- | Drop the resume-hint line and one addressed presentation bullet.
-- Ordinary bullets and addressed lines behind a preamble stay untouched.
kimiTextWith :: Protocol -> Text -> Text
kimiTextWith protocol text =
  let clean =
        T.strip
          . T.unlines
          . filter (not . ("To resume this session:" `T.isPrefixOf`))
          . T.lines
          $ text
   in scrubPresentationBullet protocol clean

-- | Best-effort extraction of a top-level @"key": "value"@ string field
-- (space after the colon optional; escapes respected).  Not a JSON parser —
-- good enough for one-line NDJSON records and flat pretty-printed objects.
jsonField :: Text -> Text -> Maybe Text
jsonField key src =
  case T.breakOn pat src of
    (_, rest)
      | T.null rest -> Nothing
      | otherwise -> jsonString (T.dropWhile (== ' ') (T.drop (T.length pat) rest))
  where
    pat = "\"" <> key <> "\":"

-- | Read a JSON string body after the opening quote, honouring backslash
-- escapes; 'Nothing' if the opening quote is missing or the string is
-- unterminated.
jsonString :: Text -> Maybe Text
jsonString t0 = case T.uncons t0 of
  Just ('"', t) -> go t []
  _ -> Nothing
  where
    go rest acc = case T.uncons rest of
      Nothing -> Nothing
      Just ('\\', r) -> case T.uncons r of
        Just (c, r') -> go r' (c : '\\' : acc)
        Nothing -> Nothing
      Just ('"', _) -> Just (T.pack (reverse acc))
      Just (c, r') -> go r' (c : acc)

-- | Unescape the common JSON string escapes; unknown escapes are kept
-- literally.  Best-effort, not a full @\\u@ decoder.
unescapeJson :: Text -> Text
unescapeJson t = case T.uncons t of
  Nothing -> t
  Just ('\\', r) -> case T.uncons r of
    Just (c, r') -> case esc c of
      Just u -> T.cons u (unescapeJson r')
      Nothing -> T.cons '\\' (T.cons c (unescapeJson r'))
    Nothing -> "\\"
  Just (c, r) -> T.cons c (unescapeJson r)
  where
    esc 'n' = Just '\n'
    esc 'r' = Just '\r'
    esc 't' = Just '\t'
    esc '"' = Just '"'
    esc '\\' = Just '\\'
    esc '/' = Just '/'
    esc _ = Nothing

-- | Recipe for the dsh CLI (the local ollama seat):
-- @dsh headless --patch BASE [--patch MODEL] --json [--session-id \<sid\>] TASK@.
--
-- The task rides the argv — @CARD\n\nUser message:\n\<prompt\>@ on a fresh
-- session, @User message:\n\<prompt\>@ on a resumed one: a resumed session
-- already carries the card, and re-prepending would burn the 16k context
-- window by duplication.  The "User message:" lead also keeps the task
-- safely non-dash-leading for the CLI's own argument parser.
--
-- Output is NDJSON: the session id is scraped from the
-- @{"type":"session",…}@ event; the reply is scrubbed to the final
-- message's text — the raw stream stays in the transcript sink.
dshCli :: Maybe Text -> FilePath -> Maybe FilePath -> FilePath -> Cli
dshCli mCard basePatch mModelPatch sessionFile =
  Cli
    { cliCommand = "dsh",
      cliArgv = \prompt mSid ->
        ["headless", "--patch", basePatch]
          <> maybe [] (\p -> ["--patch", p]) mModelPatch
          <> ["--json"]
          <> maybe [] (\sid -> ["--session-id", T.unpack sid]) mSid
          <> [T.unpack (taskFor mSid prompt)],
      cliStdin = const "",
      cliSessionFile = sessionFile,
      cliSessionId = dshSessionId,
      cliStale = \_ out -> "does not exist; omit --session-id" `T.isInfixOf` out,
      -- A turn on a session whose accumulated surface fills the context
      -- window ends @turn_end@ with @reason {"kind":"max-tokens"}@,
      -- an empty @final@, and exit 1.  Retrying appends tokens to the
      -- same overfull session, so detected attempts are never retried.
      cliExhausted = \_ out -> "\"reason\":{\"kind\":\"max-tokens\"}" `T.isInfixOf` out,
      cliScrub = dshText,
      cliStderr = StderrMerge,
      cliStderrTee = Nothing,
      cliSessionReport = Nothing
    }
  where
    taskFor mSid prompt = case (mCard, mSid) of
      (Just card, Nothing) -> card <> "\n\nUser message:\n" <> prompt
      _ -> "User message:\n" <> prompt

-- | Scrape the session id from the NDJSON @session@ event.
dshSessionId :: Text -> Maybe Text
dshSessionId out =
  case filter ("\"type\":\"session\"" `T.isInfixOf`) (T.lines out) of
    (l : _) -> jsonField "sessionId" l
    [] -> Nothing

-- | The reply is the last NDJSON @final@ event's text, unescaped; if no
-- final event exists (a crashed run), keep the whole stream visible.
dshText :: Text -> Text
dshText out =
  maybe
    (T.strip out)
    unescapeJson
    ( listToMaybe
        ( reverse
            ( mapMaybe
                (jsonField "text")
                (filter ("\"type\":\"final\"" `T.isInfixOf`) (T.lines out))
            )
        )
    )

-- | Scrape a @session_id:@ line from CLI output.
parseSessionId :: Text -> Maybe Text
parseSessionId out =
  case filter ("session_id:" `T.isPrefixOf`) (T.lines out) of
    (line : _) ->
      let sid = T.strip (T.drop (T.length "session_id:") line)
       in if T.null sid then Nothing else Just sid
    [] -> Nothing

-- | Was this invocation cut off by a signal rather than by its own work?
--
-- Exit 130 is SIGINT (128 + 2), and the CLI says so in words:
-- @Operation interrupted: waiting for model response (N.Ns elapsed)@.
-- The predicate names the outcome; 'FreeAgent.Backend' and its runtime own
-- recovery and cursor policy.
cliInterrupted :: ExitCode -> Text -> Bool
cliInterrupted code raw =
  code == ExitFailure 130 || "Operation interrupted" `T.isInfixOf` raw

-- | Was this invocation stopped at the host's own tool-iteration budget?
--
-- Hermes exits 2 both for a budget stop and for a turn that failed outright,
-- so the exit code alone cannot separate them. This predicate recognises the
-- rendered @turn_partial:true@ evidence; 'FreeAgent.Backend' also decodes the
-- JSON run report. A ceiling is terminal: replay would spend the host budget
-- again and could repeat work already published by the turn.
cliCeiling :: ExitCode -> Text -> Bool
cliCeiling code raw =
  code == ExitFailure 2 && "\nturn_partial:true" `T.isInfixOf` raw

-- | Hermes-flavoured TUI noise filter: drops session chatter, decorative
-- rules, and ANSI lines; keeps plain reply text with no trailing newline.
cleanCliOut :: Text -> Text
cleanCliOut =
  T.strip
    . T.unlines
    . filter keep
    . map T.strip
    . T.lines
  where
    keep l
      | T.null l = False
      | protocolEmptyReply defaultProtocol == l = False
      | "↪" `T.isPrefixOf` l = False
      | "kimi version" `T.isPrefixOf` l = False
      | "To resume this session:" `T.isPrefixOf` l = False
      | "session_id:" `T.isPrefixOf` l = False
      | "Warning:" `T.isPrefixOf` l = False
      | "Resumed session" `T.isInfixOf` l = False
      | "Reached maximum" `T.isInfixOf` l = False
      | "Requesting summary" `T.isInfixOf` l = False
      | "No session found matching" `T.isInfixOf` l = False
      | "Use 'hermes sessions list'" `T.isInfixOf` l = False
      | "Resume this session with:" `T.isInfixOf` l = False
      | "Shutting down" `T.isInfixOf` l = False
      | "Session:" `T.isPrefixOf` l = False
      | "Duration:" `T.isPrefixOf` l = False
      | "Messages:" `T.isPrefixOf` l = False
      | "⚕" `T.isPrefixOf` l = False
      | "❯" `T.isPrefixOf` l = False
      | "Query:" `T.isPrefixOf` l = False
      | "Initializing agent" `T.isInfixOf` l = False
      | "┊" `T.isPrefixOf` l = False
      | "hermes --resume" `T.isInfixOf` l = False
      | "hermes chat" `T.isInfixOf` l = False
      | T.any (== '\x1b') l = False
      | isDecorative l = False
      | otherwise = True
    isDecorative t =
      T.all
        ( \c ->
            c == ' '
              || c == '\r'
              || c
                `elem` ("─│┌┐└┘╭╮╰╯" :: String)
        )
        t

-- | Shared CLI recipe for hermes backends. Oneshot mode returns the final
-- message rather than the rendered tool turn. Its JSON usage report carries
-- the session id, preserving fresh-session capture and resume without putting
-- bookkeeping in the reply body.
hermesCli :: Maybe Text -> Maybe Text -> Maybe Text -> Bool -> FilePath -> Cli
hermesCli model provider reasoning yolo sessionFile =
  Cli
    { cliCommand = "hermes",
      cliArgv = \prompt mSid ->
        ["-z", T.unpack prompt]
          <> maybe [] (\m -> ["-m", T.unpack m]) model
          <> maybe [] (\p -> ["-p", T.unpack p]) provider
          <> maybe [] (\r -> ["--reasoning", T.unpack r]) reasoning
          <> ["--usage-file", usageFile]
          <> (if yolo then ["--yolo"] else [])
          <> maybe [] (\sid -> ["--resume", T.unpack sid]) mSid,
      cliStdin = const "",
      cliSessionFile = sessionFile,
      cliSessionId = parseSessionId,
      cliStale = \_ out ->
        "No session found matching" `T.isInfixOf` out
          || "Session not found" `T.isInfixOf` out,
      cliExhausted = \_ _ -> False,
      cliScrub = cleanCliOut,
      cliStderr = StderrMerge,
      cliStderrTee = Nothing,
      cliSessionReport = Just usageFile
    }
  where
    usageFile = sessionFile -<.> "usage.json"

data TranscriptOutcome = TranscriptSettled | TranscriptCancelled | TranscriptFailed
  deriving (Eq, Show)

-- | One transcript record, as JSONL appended to the transcript log.
-- A failed record carries the attempt number (1-based over all
-- invocations of the turn, initial included) and its raw evidence is
-- bounded — a crashed backend can stream unboundedly.
data TranscriptRecord = TranscriptRecord
  { trStamp :: Int,
    trTimestamp :: UTCTime,
    trExitCode :: Int,
    trElapsedMs :: Int,
    trOutcome :: TranscriptOutcome,
    trAttempt :: Maybe Int,
    trSessionId :: Maybe Text,
    trRaw :: Text
  }

-- | Encode a transcript record as a single JSON line (no trailing newline).
encodeTranscriptLine :: TranscriptRecord -> Text
encodeTranscriptLine r =
  "{"
    <> kv "post_id" (T.pack (show (trStamp r)))
    <> ","
    <> kv "ts" ("\"" <> escapeText (T.pack (show (trTimestamp r))) <> "\"")
    <> ","
    <> kv "exit_code" (T.pack (show (trExitCode r)))
    <> ","
    <> kv "elapsed_ms" (T.pack (show (trElapsedMs r)))
    <> ","
    <> kv
      "outcome"
      ( case trOutcome r of
          TranscriptSettled -> "\"settled\""
          TranscriptCancelled -> "\"cancelled\""
          TranscriptFailed -> "\"failed\""
      )
    <> ","
    <> kv "attempt" (maybe "null" (\n -> T.pack (show n)) (trAttempt r))
    <> ","
    <> kv "session_id" (maybe "null" (\t -> "\"" <> escapeText t <> "\"") (trSessionId r))
    <> ","
    <> kv "raw" ("\"" <> escapeText (trRaw r) <> "\"")
    <> "}"
  where
    kv k v = "\"" <> k <> "\":" <> v

-- | Minimal JSON string escaping: backslash, double-quote, control chars.
escapeText :: Text -> Text
escapeText = T.concatMap escChar
  where
    escChar c
      | c == '\\' = "\\\\"
      | c == '\"' = "\\\""
      | c == '\n' = "\\n"
      | c == '\r' = "\\r"
      | c == '\t' = "\\t"
      | c < '\x20' = "\\u" <> T.justifyRight 4 '0' (T.pack (showHex (fromEnum c) ""))
      | otherwise = T.singleton c
    showHex n s = case n `divMod` 16 of
      (0, d) -> hexDigit d : s
      (q, d) -> showHex q (hexDigit d : s)
    hexDigit d
      | d < 10 = chr (ord '0' + d)
      | otherwise = chr (ord 'a' + d - 10)
