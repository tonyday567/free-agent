-- | The @bus@ executable: the manual interface to the message-board log.
--
--   bus [SUBCOMMAND]
--
-- @bus@ does the log: creating a board, posting, reading, inboxes, cursors,
-- following and the census. It owns no seat runtime — an agent seat is
-- @free-agent@'s job, and that seat names its bus as an argument. Its @--root@
-- defaults to the current directory, walking up to the nearest @log.jsonl@, so
-- a bare @bus status@ in or below a board directory needs no flags.
module Main (main) where

import Data.Version (showVersion)
import FreeAgent.Cli.Bus (BusCommand, busParser, runBusCommand)
import Options.Applicative
import Paths_free_agent (version)
import System.IO (hSetEncoding, stderr, stdout, utf8)

main :: IO ()
main = do
  -- Same UTF-8 hardening as free-agent: a C-locale shell turns the census
  -- glyphs into encoding errors rather than output.
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  cmd <- execParser opts
  runBusCommand cmd

opts :: ParserInfo BusCommand
opts =
  info
    (helper <*> busParser <**> versionOption)
    ( fullDesc
        <> progDesc "The message-board log: new, post, read, inbox, watch, notify, cursor, retire, status"
        <> header "bus - the board"
    )

versionOption :: Parser (a -> a)
versionOption =
  infoOption
    ("bus " <> showVersion version)
    ( long "version"
        <> short 'V'
        <> help "Print the build version and exit"
    )
