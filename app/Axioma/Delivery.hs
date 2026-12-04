{-# LANGUAGE OverloadedStrings #-}

-- | Delivery algebra: quiet settlement, exactly-once response, and explicit
-- publication as either a root post or a reply.
module Axioma.Delivery
  ( deliveryTopic,
  )
where

import Axioma.Common (assert, mkPost, tempRoot)
import Circuit.Post (Addressed (..), Post, PostF (..), Stamped (..))
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Data.Text qualified as T
import Free.Agent.Cli (kimiTextWith)
import Free.Agent.Delivery
  ( DeliveryRefusal (..),
    Invocation (..),
    TurnResult (..),
    awaitTurn,
    deliverTo,
    directPostTo,
    mapTurnIO,
    newDeliveryGrant,
    noteStrand,
    postTo,
    replyAct,
    replyWarning,
    strandBlock,
    strandNotePath,
    strandedNote,
    takeStrandNotes,
  )
import Free.Agent.Protocol (Protocol (..), defaultProtocol, isSuppressedReply, protocolSummary)
import System.Directory (doesFileExist, removePathForcibly)

replyAct0 :: Protocol -> Text -> Text -> [Post [] Text Text]
replyAct0 protocol agent = map ($ 0) . replyAct protocol agent

deliveryTopic :: IO ()
deliveryTopic = do
  putStrLn "delivery settlement and publication"
  putStrLn "mapped settlement is shared"
  mappedEffects <- newIORef []
  let mappedTurn label = do
        base <-
          deliverTo
            ( \() _ ->
                pure
                  Invocation
                    { runInvocation = pure (TurnResponse label),
                      cancelInvocation = pure False
                    }
            )
            ()
            ""
        pure $
          mapTurnIO
            (\response -> modifyIORef' mappedEffects (<> [response]) >> pure response)
            base
  firstMapped <- mappedTurn ("first" :: Text)
  secondMapped <- mappedTurn "second"
  firstResult1 <- awaitTurn firstMapped
  firstResult2 <- awaitTurn firstMapped
  secondResult1 <- awaitTurn secondMapped
  secondResult2 <- awaitTurn secondMapped
  effects <- readIORef mappedEffects
  assert "B22 repeated awaits run one mapped effect and never share another turn's result" $
    firstResult1 == TurnResponse "first"
      && firstResult2 == firstResult1
      && secondResult1 == TurnResponse "second"
      && secondResult2 == secondResult1
      && effects == ["first", "second"]
  putStrLn "bounded direct delivery"
  grantRoot <- tempRoot "free-agent-delivery-grant"
  invocations <- newIORef (0 :: Int)
  let deliver stored =
        deliverTo
          ( \cause input ->
              pure
                Invocation
                  { runInvocation = do
                      modifyIORef' invocations (+ 1)
                      pure (TurnResponse (post (stamped (stamped cause)) <> ":" <> input)),
                    cancelInvocation = pure False
                  }
          )
          stored
          (post (stamped (stamped stored)))
  grant <- newDeliveryGrant 1
  (grantedPost, granted) <- directPostTo grant deliver grantRoot (mkPost "human" ["seat"] "first")
  case granted of
    Left _ -> assert "a one-unit grant admits the first direct post" False
    Right grantedTurn -> do
      grantedResult <- awaitTurn grantedTurn
      assert "a granted direct post causes exactly one delivery" $
        grantedResult == TurnResponse "first:first" && stamp (stamped grantedPost) == 0
  (refusedPost, refused) <- directPostTo grant deliver grantRoot (mkPost "human" ["seat"] "second")
  case refused of
    Right _ -> assert "an exhausted grant refuses the second delivery" False
    Left DeliveryBudgetExhausted ->
      assert "an exhausted grant returns an inspectable refusal with the post stamp" $
        stamp (stamped refusedPost) == 1
  invocationCount <- readIORef invocations
  assert "the refused direct post does not reach the backend" $
    invocationCount == 1
  removePathForcibly grantRoot

  -------------------------------------------------------------------------
  -- Intentional publication: only an explicit address publishes. Plain prose,
  -- LOCAL, public-looking text, and self commentary all stay local. Addressed
  -- publication carries no inferred extra audience or ancestry.
  -------------------------------------------------------------------------
  putStrLn "intentional reply-act publication"
  assert "unaddressed direct prose stays local" $
    null (replyAct0 defaultProtocol "kimi1" "ordinary direct answer")
      && replyWarning defaultProtocol "kimi1" "ordinary direct answer" == Nothing
  assert "LOCAL, public-looking, self, and empty prose stay local" $
    null (replyAct0 defaultProtocol "kimi1" "  LOCAL\nordinary local prose")
      && null (replyAct0 defaultProtocol "kimi1" "public prose")
      && null (replyAct0 defaultProtocol "kimi1" "self prose")
      && null (replyAct0 defaultProtocol "kimi1" " \n")
  assert "a prefix-first address publishes without a warning" $
    replyWarning defaultProtocol "kimi1" "@yang: explicit report" == Nothing
  assert "a later line-leading address publishes its suffix and warns about the dropped prefix" $
    case replyAct0 defaultProtocol "kimi1" "progress\n@yang: DONE\nsecond line" of
      [r] ->
        post (stamped r) == "DONE\nsecond line"
          && to (addressed (stamped r)) == ["yang"]
          && to (edged (stamped r)) == []
          && replyWarning defaultProtocol "kimi1" "progress\n@yang: DONE\nsecond line"
            == Just "🟡 kimi1: @yang: begins at character offset 9, not 0; publishing addressed suffix"
      _ -> False
  assert "a bar-prefixed diff above the address publishes only the reply" $
    case replyAct0 defaultProtocol "kimi1" "│ +;; first\n│ +;; second\n@yang: DONE" of
      [r] -> to (addressed (stamped r)) == ["yang"] && post (stamped r) == "DONE"
      _ -> False
  assert "an address in a raw diff body does not displace the final reply" $
    case replyAct0 defaultProtocol "kimi1" "@@ -0,0 +1 @@\n@alice: diff body\n@bob: reply" of
      [r] -> to (addressed (stamped r)) == ["bob"] && post (stamped r) == "reply"
      _ -> False
  assert "a later self-address is not a publication target" $
    case replyAct0 defaultProtocol "kimi1" "tool\n@bob: reply\n@kimi1: self" of
      [r] -> to (addressed (stamped r)) == ["bob"] && post (stamped r) == "reply\n@kimi1: self"
      _ -> False
  assert "a Markdown blockquote address stays local with its prose" $
    null (replyAct0 defaultProtocol "kimi1" "> @alice: quoted\nordinary direct prose")
  assert "a fenced address is ignored in favour of the real reply" $
    case replyAct0 defaultProtocol "kimi1" "```text\n@alice: hi\n```\n@bob: reply" of
      [r] -> to (addressed (stamped r)) == ["bob"] && post (stamped r) == "reply"
      _ -> False
  assert "a real address is not displaced by a later fenced quote" $
    case replyAct0 defaultProtocol "kimi1" "@bob: reply\n```text\n@carol: quoted\n```" of
      [r] ->
        to (addressed (stamped r)) == ["bob"]
          && post (stamped r) == "reply\n```text\n@carol: quoted\n```"
      _ -> False
  assert "replyAct leaves extra audience and ancestry to deliberate citation" $
    case replyAct0 defaultProtocol "kimi1" "@yang: explicit report" of
      [r] ->
        post (stamped r) == "explicit report"
          && to (addressed (stamped r)) == ["yang"]
          && to (edged (stamped r)) == []
      _ -> False
  assert "an inline address does not manufacture a recipient" $
    null (replyAct0 defaultProtocol "kimi1" "• working\n\n• @yang: DONE not-earned")
  assert "an address behind leading whitespace is an explicit recipient" $
    case replyAct0 defaultProtocol "kimi1" "  @yang: front-line report" of
      [r] ->
        to (addressed (stamped r)) == ["yang"]
          && post (stamped r) == "front-line report"
          && to (edged (stamped r)) == []
          && replyWarning defaultProtocol "kimi1" "  @yang: front-line report" == Nothing
      _ -> False
  assert "a blank leading line before the address is prefix-first, not a recovery" $
    case replyAct0 defaultProtocol "kimi1" "\n@yang: after a blank line" of
      [r] ->
        to (addressed (stamped r)) == ["yang"]
          && post (stamped r) == "after a blank line"
          && replyWarning defaultProtocol "kimi1" "\n@yang: after a blank line" == Nothing
      _ -> False
  assert "an indented address on a later line recovers its suffix with the offset" $
    case replyAct0 defaultProtocol "kimi1" "notes\n  @yang: recovered report" of
      [r] ->
        to (addressed (stamped r)) == ["yang"]
          && post (stamped r) == "recovered report"
          && replyWarning defaultProtocol "kimi1" "notes\n  @yang: recovered report"
            == Just "🟡 kimi1: @yang: begins at character offset 8, not 0; publishing addressed suffix"
      _ -> False

  putStrLn "configurable reply and presentation protocol"
  let custom =
        defaultProtocol
          { protocolAddressPrefix = "%",
            protocolAddressTerminator = "=",
            protocolPresentationBullet = "* ",
            protocolEmptyReply = "EMPTY"
          }
  assert "a supplied address grammar drives publication and warnings" $
    case replyAct0 custom "kimi1" "notes\n  %yang= custom report" of
      [r] ->
        to (addressed (stamped r)) == ["yang"]
          && post (stamped r) == "custom report"
          && replyWarning custom "kimi1" "notes\n  %yang= custom report"
            == Just "🟡 kimi1: %yang= begins at character offset 8, not 0; publishing addressed suffix"
      _ -> False
  assert "neither protocol implicitly reads the other's address" $
    null (replyAct0 custom "kimi1" "@yang: legacy")
      && null (replyAct0 defaultProtocol "kimi1" "%yang= custom")
  assert "the Kimi presentation scrub uses the same custom address prefix" $
    kimiTextWith custom "* %yang= custom report" == "%yang= custom report"
  assert "empty-reply suppression is configured, not a private runner literal" $
    isSuppressedReply custom "  EMPTY\n" && not (isSuppressedReply defaultProtocol "EMPTY")
  assert "help derives the address convention from the supplied protocol" $
    "%name=" `T.isInfixOf` protocolSummary custom

  -------------------------------------------------------------------------
  -- Stranded-reply notes: a reply published only from its later-line address
  -- leaves a note for the seat's next delivery; reading the note clears it;
  -- clean, prefix-first, and local replies leave none.
  -------------------------------------------------------------------------
  putStrLn "stranded-reply notes"
  strandRoot <- tempRoot "free-agent-strand-note"
  strandCause <- postTo strandRoot (mkPost "yang" ["kimi1"] "STRAND")
  assert "a stranded reply renders one note naming delivery, recipient, and loss" $
    case strandedNote defaultProtocol "kimi1" strandCause "notes\n@yang: stranded report" of
      Just n ->
        ("🟡 your reply for delivery " <> T.pack (show (stamp (stamped strandCause)))) `T.isPrefixOf` n
          && "`@yang:`" `T.isInfixOf` n
          && "did not reach the bus" `T.isInfixOf` n
      Nothing -> False
  assert "notes are silent for clean, prefix-first, and self-addressed replies" $
    all
      (== Nothing)
      [ strandedNote defaultProtocol "kimi1" strandCause "ordinary direct answer",
        strandedNote defaultProtocol "kimi1" strandCause "@yang: prefix-first report",
        strandedNote defaultProtocol "kimi1" strandCause "  LOCAL\nthinking",
        strandedNote defaultProtocol "kimi1" strandCause "tool\n@kimi1: self only"
      ]
  noteStrand defaultProtocol strandRoot "kimi1" strandCause "notes\n@yang: stranded report"
  strandFile <- doesFileExist (strandNotePath strandRoot "kimi1")
  assert "the note lands under .strand-<seat>" strandFile
  notesRead <- takeStrandNotes strandRoot "kimi1"
  assert "the next delivery reads the note" $
    case notesRead of
      [n] -> "did not reach the bus" `T.isInfixOf` n
      _ -> False
  assert "the block renders under a Harness notes header" $
    strandBlock notesRead == "\n\nHarness notes:\n" <> T.intercalate "\n" notesRead
  strandGone <- doesFileExist (strandNotePath strandRoot "kimi1")
  secondRead <- takeStrandNotes strandRoot "kimi1"
  assert "reading the notes clears them" $ not strandGone && null secondRead
  noteStrand defaultProtocol strandRoot "kimi1" strandCause "ordinary direct answer"
  quietRead <- takeStrandNotes strandRoot "kimi1"
  assert "a clean reply leaves no note" (null quietRead)
  removePathForcibly strandRoot
