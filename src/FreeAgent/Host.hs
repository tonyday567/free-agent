-- | One-shot host algebra over free-agent seats.
--
-- A 'Host' is a named effectful seat that receives arguments drawn from the
-- body of an incoming post and produces lines of output. External backend
-- construction lives under 'FreeAgent.Backend'; generic host execution and
-- response mapping live here.
module FreeAgent.Host
  ( BodyMode (..),
    Host (..),
    mkHost,
    hostResponse,
    hostBody,
  )
where

import Circuit.Category (K (..))
import Circuit.Channel (Channel (Channel))
import Circuit.Post (PendingPost, Post (..), pendingPost)
import Data.Text (Text)
import Data.Text qualified as T
import FreeAgent.Agent (PostAgent)
import Numeric.Natural (Natural)

-- $setup
-- >>> :set -XOverloadedStrings
-- >>> import FreeAgent.Host
-- >>> import FreeAgent.Agent

-- | How to turn a post body into arguments for 'hostRun'.
data BodyMode
  = -- | Split on whitespace (default).
    BodyWords
  | -- | Split on newlines.
    BodyLines
  | -- | Pass the whole body as a single argument.
    BodyWhole
  deriving (Show, Eq)

-- | A one-shot host seat.
--
-- The host receives arguments derived from the body of an incoming post and
-- produces output lines. The caller decides how to turn those lines back into
-- posts; 'hostBody' uses the default mapping (reply to sender).
--
-- The default is the design card's branching factor exactly 1: a reply
-- addresses the sender only, and the @all@ magic top is localised by
-- 'deliversTo', never propagated into replies (a reply carrying @all@
-- would re-broadcast — the amplifier the card flags). Reply-all widening
-- is a seat-level choice for the deferred address-type wave.
data Host = Host
  { -- | Name used as the 'from' field of reply posts.
    hostName :: Text,
    -- | How to split the incoming post body before calling 'hostRun'.
    hostBodyMode :: BodyMode,
    -- | Run the host on the prepared arguments.
    hostRun :: [Text] -> IO [Text]
  }

-- | Smart constructor with the default 'BodyWords' mode.
mkHost :: Text -> ([Text] -> IO [Text]) -> Host
mkHost name f = Host name BodyWords f

-- | Split a post body according to the host's 'BodyMode'.
bodyArgs :: BodyMode -> Text -> [Text]
bodyArgs BodyWords = T.words
bodyArgs BodyLines = T.lines
bodyArgs BodyWhole = (: [])

-- | Run a host on one post and apply the default reply-to-sender mapping.
-- The caller supplies the commit stamp for each response constructor.
hostResponse :: Host -> Post Natural [] Text Text -> IO [PendingPost Natural [] Text Text]
hostResponse h p = do
  outs <- hostRun h (bodyArgs (hostBodyMode h) (post p))
  pure [pendingPost [hostName h] (from p) o | o <- outs]

-- | Turn a host into an agent. Commit retains the current post; emit runs its
-- 'hostResponse'.
hostBody :: Host -> PostAgent [Post Natural [] Text Text]
hostBody h =
  Channel
    (K (\(_, input) -> pure [input]))
    (K (\inputs -> (inputs,) <$> fmap concat (traverse (hostResponse h) inputs)))
