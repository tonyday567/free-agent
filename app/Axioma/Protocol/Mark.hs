{-# LANGUAGE OverloadedStrings #-}

-- | A status label is content; a bare first-line mark is control.
module Axioma.Protocol.Mark
  ( markTopic,
  )
where

import Circuit.Axioma.Test (Verbosity (..), checkV)
import Circuit.Post (PendingPost, pendingPost)
import Control.Monad (when)
import Data.Text (Text)
import FreeAgent.Protocol.Mark (Mark (..), controlMark, markGlyph, markOf)
import Numeric.Natural (Natural)

yin215 :: Text
yin215 = "🟢 tranche 1 done. rev 580087c619b10ecfd9fbf1fccd4e87a7a6a3d311 (coffee, main). 11 files, +359."

yin223 :: Text
yin223 = "🟢 tranche 4 done. loom/bus-postmortem.md at a7189b9418ede2a640b322dafde796c993461019 (coffee, main). 247 lines, every claim citing post ids."

markOf' :: PendingPost Natural [] Text Text -> Maybe Mark
markOf' = markOf . ($ 0)

controlMark' :: PendingPost Natural [] Text Text -> Maybe Mark
controlMark' = controlMark . ($ 0)

markTopic :: Verbosity -> IO [Bool]
markTopic verbosity = do
  when (verbosity == Axioms) $ putStrLn "the halt form (Y1)"
  sequence
    [ checkV verbosity "Y1a both death cases carry the grammar but not the control form" $
        (markOf' (pendingPost ["yang"] ["yin"] yin215) == Just Landed)
          && (controlMark' (pendingPost ["yang"] ["yin"] yin215) == Nothing)
          && (markOf' (pendingPost ["yang"] ["yin"] yin223) == Just Landed)
          && (controlMark' (pendingPost ["yang"] ["yin"] yin223) == Nothing),
      checkV verbosity "Y1b a bare glyph stops the seat, whatever the author" $
        controlMark' (pendingPost ["runner"] ["yin"] (markGlyph Landed)) == Just Landed
          && controlMark' (pendingPost ["yang"] ["yin"] (markGlyph StandDown)) == Just StandDown,
      checkV verbosity "Y1c a bare first line is control, and its reason rides below it" $
        controlMark' (pendingPost ["runner"] ["yin"] (markGlyph StandDown <> "\nautomatic refresh at 123 prompt tokens"))
          == Just StandDown,
      checkV verbosity "Y1d the loop's own failure relay is not a stop order" $
        controlMark' (pendingPost ["board-grok"] ["yung"] (markGlyph Escalate <> " handler failed: user error"))
          == Nothing,
      checkV verbosity "Y1e a mark inside the body is not an envelope" $
        controlMark' (pendingPost ["yang"] ["yin"] ("status: " <> markGlyph Landed <> " landed")) == Nothing
    ]
