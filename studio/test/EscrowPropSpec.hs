{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}

module EscrowPropSpec (propertyTests) where

import Prelude
import Control.Exception (SomeException, evaluate, try)
import Test.Tasty (TestTree, testGroup)

import qualified Test.Tasty.QuickCheck as QC
import qualified Data.ByteString.Char8 as C8

import qualified PlutusTx.Builtins as Builtins
import qualified PlutusLedgerApi.V2 as PlutusV2

import Escrow
import EscrowTestSupport
import qualified PlutusTx as PlutusTx

-- IMPORTANT:
-- This module assumes the following shared test helpers already exist
-- in a support module or are re-exported from another test module:
--
--   baseDatum
--   threadCs1, threadTn1, emptyCs, emptyTn
--   clientPkh, freelancerPkh, arbitratorPkh
--   lockedValue, scriptTxOut, pubKeyTxOut, mkCtx
--   beforeDl, afterDl, adaValue
--
-- The best approach is to move those into:
--   tests/EscrowTestSupport.hs
-- and import that module here, e.g.:
--
-- import EscrowTestSupport
--
-- If you have not done that yet, paste those shared helpers into this file
-- temporarily.

--------------------------------------------------------------------------------
-- Property-based test helpers
--------------------------------------------------------------------------------
-- | QuickCheck property that checks whether the escrow validator succeeds
-- | for a given datum, redeemer, and script context.
-- |
-- | This property is used when we expect the validator to approve the
-- | transaction. In other words, the test passes only if 'mkValidator'
-- | evaluates successfully and returns 'True'.
-- |
-- | The function takes three inputs:
-- | - 'EscrowDatum': the current on-chain state stored at the script.
-- | - 'EscrowAction': the redeemer that says what action is being performed.
-- | - 'PlutusV2.ScriptContext': the full transaction context being checked.
-- |
-- | The body uses 'QC.ioProperty' because exception handling with 'try'
-- | happens in the 'IO' world. QuickCheck normally expects a pure property,
-- | so 'ioProperty' is the bridge that lets us run IO and still return a test.
-- |
-- | The expression 'evaluate (mkValidator dat red ctx)' is important because
-- | it forces Haskell to actually run the validator. Without 'evaluate',
-- | an exception could stay hidden due to laziness and would not be caught
-- | where we expect.
-- |
-- | The call to 'try' catches runtime exceptions and converts the result into:
-- | - 'Left e' if an exception happened
-- | - 'Right result' if evaluation finished normally
-- |
-- | We then interpret the result as follows:
-- | - If we get 'Left e', the property fails because the validator crashed
-- |   unexpectedly. This usually means there is a bug in the validator logic
-- |   or in how the test case was constructed.
-- | - If we get 'Right False', the property also fails, because the validator
-- |   ran normally but rejected the transaction.
-- | - If we get 'Right True', the property passes, because the validator
-- |   accepted the transaction exactly as expected.
-- |
-- | The use of 'QC.counterexample' gives a beginner-friendly failure message.
-- | This makes debugging easier because QuickCheck will show whether the issue
-- | was an exception or simply a returned 'False'.
propSucceeds ::
  EscrowDatum ->
  EscrowAction ->
  PlutusV2.ScriptContext ->
  QC.Property
propSucceeds dat red ctx = QC.ioProperty $ do
  r <- try (evaluate (mkValidator dat red ctx)) :: IO (Either SomeException Bool)
  pure $
    case r of
      Left e  -> QC.counterexample ("unexpected exception: " <> show e) False
      Right False -> QC.counterexample "validator returned False" False
      Right True  -> QC.property True


-- | QuickCheck property that checks whether the escrow validator fails
-- | for a given datum, redeemer, and script context.
-- |
-- | This property is the opposite of 'propSucceeds'. It is used when we expect
-- | the validator to reject the transaction. In a smart contract test suite,
-- | this is just as important as success testing, because a secure validator
-- | must reject invalid actions correctly.
-- |
-- | The function takes the same three inputs as 'propSucceeds':
-- | - the datum, which represents the current escrow state
-- | - the redeemer, which represents the attempted action
-- | - the script context, which describes the spending transaction
-- |
-- | Just like before, 'QC.ioProperty' is needed because we are doing exception
-- | handling in IO. The validator is forced with 'evaluate' so that any hidden
-- | error becomes visible during the test.
-- |
-- | The call to 'try' returns:
-- | - 'Left _' if the validator throws an exception
-- | - 'Right False' if the validator finishes and returns False
-- | - 'Right True' if the validator finishes and returns True
-- |
-- | For this property, both an exception and a returned 'False' are treated
-- | as acceptable failure outcomes:
-- | - 'Left _' means the validator did not allow the transaction, so the
-- |   property passes.
-- | - 'Right False' also means the validator rejected the transaction, so the
-- |   property passes.
-- | - 'Right True' means the validator accepted something that should have been
-- |   rejected, so the property fails with a clear message.
-- |
-- | This function helps beginners understand an important testing idea:
-- | when testing validators, "failure" can mean either a controlled False
-- | result or a thrown validation error, depending on how the validator is written.
propFails ::
  EscrowDatum ->
  EscrowAction ->
  PlutusV2.ScriptContext ->
  QC.Property
propFails dat red ctx = QC.ioProperty $ do
  r <- try (evaluate (mkValidator dat red ctx)) :: IO (Either SomeException Bool)
  pure $
    case r of
      Left _     -> QC.property True
      Right False -> QC.property True
      Right True  -> QC.counterexample "validator unexpectedly succeeded" False


-- | Builds a 'BuiltinByteString' from an 'Int'.
-- |
-- | This helper function is small, but very useful in generators. Plutus code
-- | often uses 'BuiltinByteString' rather than ordinary Haskell strings, so
-- | test data must sometimes be converted into the format expected by on-chain code.
-- |
-- | Here is how it works step by step:
-- | - 'show n' converts the integer into a normal Haskell string such as "42".
-- | - 'C8.pack' turns that string into a regular bytestring.
-- | - 'Builtins.toBuiltin' converts the regular bytestring into a
-- |   'BuiltinByteString', which is the type commonly used in Plutus.
-- |
-- | For example:
-- | - 'mkBs 7' becomes the byte representation of the text "7"
-- | - 'mkBs 123' becomes the byte representation of the text "123"
-- |
-- | This function is often used to create simple hash-like placeholder values
-- | in tests, even though they are not cryptographic hashes. It gives us
-- | deterministic byte content that is easy to generate.
mkBs :: Int -> Builtins.BuiltinByteString
mkBs n = Builtins.toBuiltin (C8.pack (show n))


-- | Generates a random 'EscrowDatum' representing a funded escrow state.
-- |
-- | This generator creates test data for the situation where a project has
-- | already been funded, but no submission has been made yet.
-- |
-- | It is a QuickCheck generator, so every time it runs, it builds a fresh
-- | datum with random but valid-looking values inside safe ranges.
-- |
-- | The generated fields are chosen as follows:
-- | - 'pid' is a random project identifier between 1 and 1,000,000.
-- | - 'amt' is a random escrow amount between 2,000,000 and 200,000,000.
-- | - 'feeAmt' is a random fee between 0 and the full amount, so it can never
-- |   exceed the escrow amount.
-- | - 'dlI' is a random integer used to build a 'POSIXTime' deadline.
-- | - 'h' is a random byte string used as a placeholder work hash.
-- | - 'useThread' randomly decides whether the datum should include a thread token.
-- |
-- | The thread-token choice is important because some tests may want to check
-- | behavior both with and without threading information present.
-- | If 'useThread' is True, the generator uses 'threadCs1' and 'threadTn1'.
-- | If it is False, it uses empty currency symbol and token name values.
-- |
-- | Finally, the generator starts from 'baseDatum' and updates only the fields
-- | relevant to a funded state:
-- | - 'projectId' gets the random project id
-- | - 'amount' gets the escrow amount
-- | - 'fee' gets the fee
-- | - 'deadline' gets the deadline
-- | - 'workHash' gets the generated hash
-- | - 'submissionHash' is set to 'Nothing' because nothing has been submitted yet
-- | - 'status' is set to 'Funded'
-- | - thread-token fields are set according to the random choice
-- |
-- | This generator is a foundation for other generators, because many other
-- | escrow states can be built by starting from a funded datum and modifying it.
genFundedDatum :: QC.Gen EscrowDatum
genFundedDatum = do
  pid <- QC.chooseInteger (1, 1_000_000)
  amt <- QC.chooseInteger (2_000_000, 200_000_000)
  feeAmt <- QC.chooseInteger (0, amt)
  dlI <- QC.chooseInteger (100, 100_000)
  let dl = PlutusV2.POSIXTime dlI
  h <- mkBs <$> (QC.arbitrary :: QC.Gen Int)
  useThread <- QC.arbitrary
  let (cs, tn) =
        if useThread
          then (threadCs1, threadTn1)
          else (emptyCs, emptyTn)
  pure $
    baseDatum
      { projectId = pid
      , amount = amt
      , fee = feeAmt
      , deadline = dl
      , workHash = h
      , submissionHash = Nothing
      , status = Funded
      , threadCs = cs
      , threadTn = tn
      }


-- | Generates a random 'EscrowDatum' representing an accepted escrow state.
-- |
-- | This generator reuses 'genFundedDatum' instead of rebuilding everything
-- | from scratch. That is a good design choice because it avoids repeating code
-- | and keeps related generators consistent with each other.
-- |
-- | First, it generates a valid funded datum. Then it changes only one field:
-- | - 'status' becomes 'Accepted'
-- |
-- | This means all the other values, such as project id, amount, fee, deadline,
-- | work hash, and thread-token settings, remain exactly as produced by the
-- | funded generator.
-- |
-- | Conceptually, this models the idea that an accepted escrow state is very
-- | similar to a funded state, except that the workflow has moved forward.
genAcceptedDatum :: QC.Gen EscrowDatum
genAcceptedDatum = do
  d <- genFundedDatum
  pure d { status = Accepted }


-- | Generates a submitted-case test value consisting of:
-- | - an 'EscrowDatum' in the 'Submitted' state
-- | - the exact submission hash that was stored in that datum
-- |
-- | The return type is a pair:
-- | '(EscrowDatum, BuiltinByteString)'
-- |
-- | This is useful in tests where we want both the full datum and also the
-- | submission hash as a separate value for building redeemers, checking outputs,
-- | or comparing expected values.
-- |
-- | The generator works in three steps:
-- | 1. It starts from 'genAcceptedDatum', because submission normally happens
-- |    after acceptance.
-- | 2. It generates a random integer and converts it into a byte string using 'mkBs'.
-- |    This becomes the simulated submission hash.
-- | 3. It updates the datum so that:
-- |    - 'status' becomes 'Submitted'
-- |    - 'submissionHash' becomes 'Just sub'
-- |
-- | The same 'sub' value is also returned separately as the second component
-- | of the pair. This avoids recomputing or extracting it later in the test.
-- |
-- | This pattern is helpful for beginners because it shows that generators can
-- | return more than one useful piece of information when a test needs both
-- | a structure and one of its key internal values.
genSubmittedCase :: QC.Gen (EscrowDatum, Builtins.BuiltinByteString)
genSubmittedCase = do
  d <- genAcceptedDatum
  n <- QC.arbitrary :: QC.Gen Int
  let sub = mkBs n
  pure
    ( d
        { status = Submitted
        , submissionHash = Just sub
        }
    , sub
    )


-- | Generates a random 'EscrowDatum' representing a disputed escrow state.
-- |
-- | This generator builds on 'genAcceptedDatum' and changes only the status
-- | to 'Disputed'. This is another example of layering generators in a simple
-- | and readable way.
-- |
-- | The idea is that a disputed datum still shares most of its structure with
-- | earlier states. Only the workflow status changes. Reusing earlier generators
-- | keeps the test setup realistic and reduces duplication.
-- |
-- | This generator is useful when writing tests for dispute resolution logic,
-- | such as checking who may act, what payouts are allowed, or whether certain
-- | transitions are blocked once a dispute exists.
genDisputedDatum :: QC.Gen EscrowDatum
genDisputedDatum = do
  d <- genAcceptedDatum
  pure d { status = Disputed }


-- | Generates a funded datum that definitely contains the thread token fields.
-- |
-- | This generator is more specific than 'genFundedDatum'. The earlier generator
-- | may or may not include thread-token information, depending on a random choice.
-- | This one removes that uncertainty.
-- |
-- | It works by:
-- | 1. Generating a normal funded datum
-- | 2. Overwriting the thread-token fields with fixed threaded values
-- |
-- | More precisely:
-- | - 'threadCs' is forced to 'threadCs1'
-- | - 'threadTn' is forced to 'threadTn1'
-- |
-- | This is useful when a property specifically needs a datum that is definitely
-- | threaded, for example when testing NFT-threading rules, unique state token
-- | checks, or logic that requires the presence of a thread token.
-- |
-- | A beginner should notice the testing pattern here:
-- | start with a broad generator, then make a specialized version by overriding
-- | the fields that matter for a particular scenario.
genThreadedFundedDatum :: QC.Gen EscrowDatum
genThreadedFundedDatum = do
  d <- genFundedDatum
  pure d { threadCs = threadCs1, threadTn = threadTn1 }


-- | Generates a submitted datum designed to represent an underpayment scenario.
-- |
-- | This generator is not just creating a normal workflow state. It is creating
-- | a state that is useful for negative testing. In other words, it tries to
-- | produce values that should help the validator detect an invalid situation.
-- |
-- | The name suggests the main idea: the escrow has been submitted, but the fee
-- | is chosen so that it is strictly less than the amount.
-- |
-- | Here is how the values are chosen:
-- | - 'amt' is at least 2,000,001, which ensures that 'amt - 1' is still valid.
-- | - 'feeAmt' is chosen between 0 and 'amt - 1', so the fee is guaranteed to be
-- |   smaller than the amount.
-- | - Two byte strings are generated:
-- |   - 'h1' for the work hash
-- |   - 'h2' for the submission hash
-- |
-- | The produced datum has:
-- | - a random project id
-- | - a valid deadline
-- | - a work hash
-- | - 'submissionHash = Just h2'
-- | - 'status = Submitted'
-- |
-- | This generator is especially useful when testing rules related to payout,
-- | accounting, or required balances after submission. It gives the test suite
-- | structured data that looks realistic but may violate financial expectations.
-- |
-- | For beginners, this is a good example of a "targeted invalid-case generator":
-- | instead of generating anything at random, it deliberately shapes the data
-- | toward a scenario that should trigger failure checks.
genUnderpaySubmittedCase :: QC.Gen EscrowDatum
genUnderpaySubmittedCase = do
  pid <- QC.chooseInteger (1, 1_000_000)
  amt <- QC.chooseInteger (2_000_001, 200_000_000)
  feeAmt <- QC.chooseInteger (0, amt - 1)
  dl1 <- QC.chooseInteger (100, 100_000)
  let dl = PlutusV2.POSIXTime dl1
  h1 <- mkBs <$> (QC.arbitrary :: QC.Gen Int)
  h2 <- mkBs <$> (QC.arbitrary :: QC.Gen Int)
  pure $
    baseDatum
      { projectId = pid
      , amount = amt
      , fee = feeAmt
      , deadline = dl
      , workHash = h1
      , submissionHash = Just h2
      , status = Submitted
      }


-- | Generates a datum with an invalid fee configuration.
-- |
-- | This generator is explicitly designed for failure testing. It creates a datum
-- | where the fee is greater than the escrow amount, which should normally be
-- | considered invalid.
-- |
-- | The construction makes that invalid relationship guaranteed:
-- | - 'amt' is chosen between 1 and 10,000,000
-- | - 'extra' is chosen between 1 and 1,000,000
-- | - 'fee' is then set to 'amt + extra'
-- |
-- | Because 'extra' is always at least 1, the fee is always strictly larger
-- | than the amount. This makes the datum unrealistic on purpose.
-- |
-- | Other fields are filled in with reasonable random values:
-- | - a project id
-- | - a deadline
-- | - a work hash
-- | - no submission hash yet
-- | - 'status = Funded'
-- |
-- | This generator is useful for testing validation rules that should reject
-- | impossible or inconsistent financial data. If the validator accepts a datum
-- | like this in a context where it should not, that may reveal a serious bug.
-- |
-- | For a beginner, the key lesson is this:
-- | property-based testing is not only about generating valid random data.
-- | It is also about generating intentionally broken data to prove that the
-- | validator rejects bad states correctly.
genInvalidFeeDatum :: QC.Gen EscrowDatum
genInvalidFeeDatum = do
  pid <- QC.chooseInteger (1, 1_000_000)
  amt <- QC.chooseInteger (1, 10_000_000)
  extra <- QC.chooseInteger (1, 1_000_000)
  dl1 <- QC.chooseInteger (100, 100_000)
  let dl = PlutusV2.POSIXTime dl1
  h <- mkBs <$> (QC.arbitrary :: QC.Gen Int)
  pure $
    baseDatum
      { projectId = pid
      , amount = amt
      , fee = amt + extra
      , deadline = dl
      , workHash = h
      , submissionHash = Nothing
      , status = Funded
      }
--------------------------------------------------------------------------------
-- Extra generators / equality helpers
--------------------------------------------------------------------------------
-- | Generates a random 'EscrowStatus' value.
-- |
-- | This generator is used when we want QuickCheck to pick one of the valid
-- | escrow states at random. It is a simple way to produce status values for
-- | tests without having to write each case by hand.
-- |
-- | The function uses 'QC.elements', which means QuickCheck will choose one item
-- | from the given list. In this case, the possible results are:
-- | - 'Funded'
-- | - 'Accepted'
-- | - 'Submitted'
-- | - 'Disputed'
-- |
-- | This is useful in tests such as serialization roundtrips, where we want to
-- | confirm that every valid status can be encoded and decoded correctly.
-- |
-- | For a beginner, the main idea is this:
-- | this function does not build a whole datum. It only generates one valid
-- | status value from the escrow workflow.
genEscrowStatus :: QC.Gen EscrowStatus
genEscrowStatus =
  QC.elements [Funded, Accepted, Submitted, Disputed]


-- | Generates a random 'EscrowAction' value.
-- |
-- | This generator is used when we want QuickCheck to test different redeemer
-- | actions that may be sent to the validator. Since the redeemer tells the
-- | contract what the user is trying to do, generating many actions helps us
-- | test the validator more thoroughly.
-- |
-- | The function uses 'QC.oneof', which means QuickCheck will choose one of
-- | several generator branches.
-- |
-- | Some actions are simple fixed constructors, such as:
-- | - 'Accept'
-- | - 'Approve'
-- | - 'Refund'
-- | - 'RaiseDispute'
-- | - 'ResolveToFreelancer'
-- | - 'ResolveToClient'
-- | - 'CancelBeforeAcceptance'
-- |
-- | One action needs extra data:
-- | - 'SubmitWork' requires a 'BuiltinByteString'
-- |
-- | For that case, the generator first creates a random 'Int', converts it to
-- | a byte string with 'mkBs', and then wraps it inside 'SubmitWork'.
-- |
-- | This design is important because it shows that not all constructors are
-- | equally simple. Some need payload data, and a good generator must know
-- | how to create that data too.
-- |
-- | This generator is especially useful for roundtrip tests, because it lets us
-- | check that every kind of escrow action can be serialized and deserialized.
genEscrowAction :: QC.Gen EscrowAction
genEscrowAction =
  QC.oneof
    [ pure Accept
    , SubmitWork . mkBs <$> (QC.arbitrary :: QC.Gen Int)
    , pure Approve
    , pure Refund
    , pure RaiseDispute
    , pure ResolveToFreelancer
    , pure ResolveToClient
    , pure CancelBeforeAcceptance
    ]


-- | Generates an 'EscrowDatum' whose status is definitely not 'Funded'.
-- |
-- | This generator is useful when writing negative tests for actions that are
-- | only valid in the funded state. Instead of generating any datum at all,
-- | it deliberately generates only datums that violate that requirement.
-- |
-- | The function uses 'QC.oneof' to choose one of three cases:
-- | - an accepted datum
-- | - a submitted datum
-- | - a disputed datum
-- |
-- | The expression 'fmap fst genSubmittedCase' is used because
-- | 'genSubmittedCase' returns a pair:
-- | '(EscrowDatum, BuiltinByteString)'
-- |
-- | In this generator, we only need the datum itself, not the separate
-- | submission hash, so 'fst' extracts the first part of the pair.
-- |
-- | This generator helps test rules like:
-- | "Accept should fail unless the current state is Funded."
-- |
-- | For beginners, this is an example of a targeted generator that excludes
-- | a specific valid case on purpose so that failure properties can be tested.
genNonFundedDatum :: QC.Gen EscrowDatum
genNonFundedDatum =
  QC.oneof
    [ genAcceptedDatum
    , fmap fst genSubmittedCase
    , genDisputedDatum
    ]


-- | Generates an 'EscrowDatum' whose status is definitely not 'Accepted'.
-- |
-- | This generator is similar in spirit to 'genNonFundedDatum', but here the
-- | excluded state is 'Accepted'. It is useful when testing actions that should
-- | only be allowed after acceptance.
-- |
-- | The generator chooses one of these cases:
-- | - a funded datum
-- | - a submitted datum
-- | - a disputed datum
-- |
-- | This means every generated result is guaranteed to violate the condition
-- | "status must be Accepted".
-- |
-- | Such a generator is especially helpful for properties like:
-- | "Submitting work should fail when the escrow is not in the accepted state."
-- |
-- | For a beginner, this function demonstrates a very practical testing idea:
-- | instead of checking failure with arbitrary random data, create a generator
-- | that directly focuses on the invalid states relevant to the rule.
genNonAcceptedDatum :: QC.Gen EscrowDatum
genNonAcceptedDatum =
  QC.oneof
    [ genFundedDatum
    , fmap fst genSubmittedCase
    , genDisputedDatum
    ]


-- | Generates an 'EscrowDatum' that is invalid for raising a dispute.
-- |
-- | The name tells us the purpose clearly: this generator is meant to produce
-- | datums in states where the 'RaiseDispute' action should not be allowed.
-- |
-- | It chooses one of two possibilities:
-- | - a funded datum
-- | - a disputed datum
-- |
-- | This means the generator avoids states like 'Accepted' or 'Submitted' if
-- | those are the states where raising a dispute is meant to happen.
-- |
-- | A funded datum is invalid because the work process has not progressed to
-- | the point where a dispute makes sense yet.
-- |
-- | A disputed datum is invalid because the dispute has already been raised,
-- | so raising it again should not be allowed.
-- |
-- | This kind of generator is helpful for transition-invariant testing, because
-- | it gives us focused invalid inputs that should cause the validator to fail.
genInvalidDisputeStateDatum :: QC.Gen EscrowDatum
genInvalidDisputeStateDatum =
  QC.oneof
    [ genFundedDatum
    , genDisputedDatum
    ]


-- | Compares two 'EscrowAction' values for equality.
-- |
-- | This function is a manual equality checker for the 'EscrowAction' type.
-- | It returns 'True' when both actions are the same constructor and, when
-- | needed, carry the same internal data.
-- |
-- | Most constructors are simple and have no extra payload, so matching them
-- | is straightforward. For example:
-- | - '(Accept, Accept)' gives 'True'
-- | - '(Approve, Approve)' gives 'True'
-- | - '(Refund, Refund)' gives 'True'
-- |
-- | The special case is 'SubmitWork', because it contains a byte string.
-- | In that case, the function must compare the payload too:
-- | - '(SubmitWork x, SubmitWork y)' is 'True' only when 'x == y'
-- |
-- | Any mismatched pair falls through to the final case '_' and returns 'False'.
-- |
-- | A beginner may ask why this function is needed instead of using '(==)'.
-- | The answer is usually that the type may not have a standard 'Eq' instance,
-- | or the author wants explicit control over how equality is checked in tests.
-- |
-- | This function is especially useful in roundtrip tests, where we encode an
-- | action, decode it again, and then check whether the result still represents
-- | the same action.
eqEscrowAction :: EscrowAction -> EscrowAction -> Bool
eqEscrowAction a b =
  case (a, b) of
    (Accept, Accept) -> True
    (SubmitWork x, SubmitWork y) -> x == y
    (Approve, Approve) -> True
    (Refund, Refund) -> True
    (RaiseDispute, RaiseDispute) -> True
    (ResolveToFreelancer, ResolveToFreelancer) -> True
    (ResolveToClient, ResolveToClient) -> True
    (CancelBeforeAcceptance, CancelBeforeAcceptance) -> True
    _ -> False


--------------------------------------------------------------------------------
-- Extra property tests: roundtrips
--------------------------------------------------------------------------------

-- | Checks that 'EscrowStatus' survives a serialization roundtrip.
-- |
-- | A roundtrip test means:
-- | 1. Convert a value to on-chain data
-- | 2. Convert it back again
-- | 3. Check whether the recovered value is the same as the original
-- |
-- | This property uses 'QC.forAll genEscrowStatus' so that QuickCheck will
-- | repeatedly test the property with many randomly chosen status values.
-- |
-- | For each generated status 's', the property does:
-- | - 'PlutusTx.toBuiltinData s' to encode the status into builtin data
-- | - 'PlutusTx.fromBuiltinData ...' to try decoding it back
-- |
-- | There are two possible outcomes:
-- | - 'Just s'' means decoding succeeded, so we compare 's' and 's'' using
-- |   'eqEscrowStatus'
-- | - 'Nothing' means decoding failed, so the property fails with a clear
-- |   counterexample message
-- |
-- | This kind of test is very important in Plutus code because datums and
-- | redeemers are passed around as serialized builtin data. If encoding and
-- | decoding do not agree, the contract may fail on-chain.
-- |
-- | For beginners, this property shows how to test not business logic, but
-- | data-format correctness.
prop_status_roundtrip :: QC.Property
prop_status_roundtrip =
  QC.forAll genEscrowStatus $ \s ->
    case PlutusTx.fromBuiltinData (PlutusTx.toBuiltinData s) of
      Just s' -> QC.property (eqEscrowStatus s s')
      Nothing -> QC.counterexample "EscrowStatus roundtrip decode failed" False


-- | Checks that 'EscrowAction' survives a serialization roundtrip.
-- |
-- | This property is the same idea as 'prop_status_roundtrip', but now it is
-- | applied to redeemer actions instead of status values.
-- |
-- | The generator 'genEscrowAction' produces many possible escrow actions,
-- | including constructors with and without payload data.
-- |
-- | For each action 'a', the test:
-- | - encodes it with 'PlutusTx.toBuiltinData'
-- | - decodes it with 'PlutusTx.fromBuiltinData'
-- | - compares the original and decoded values using 'eqEscrowAction'
-- |
-- | The custom equality function is important here because 'SubmitWork' carries
-- | a byte string payload, and the comparison must confirm that the payload is
-- | preserved too.
-- |
-- | The property passes when decoding succeeds and the decoded action matches
-- | the original one.
-- |
-- | It fails when:
-- | - decoding returns 'Nothing', meaning the serialized form could not be read
-- |   back into an 'EscrowAction'
-- | - or the decoded value does not match the original
-- |
-- | This test gives confidence that redeemers can safely move between Haskell
-- | values and Plutus builtin data without changing meaning.
prop_action_roundtrip :: QC.Property
prop_action_roundtrip =
  QC.forAll genEscrowAction $ \a ->
    case PlutusTx.fromBuiltinData (PlutusTx.toBuiltinData a) of
      Just a' -> QC.property (eqEscrowAction a a')
      Nothing -> QC.counterexample "EscrowAction roundtrip decode failed" False


-- | Checks that a funded 'EscrowDatum' survives a serialization roundtrip.
-- |
-- | This property focuses on datums, which are more complex than statuses or
-- | actions because they contain many fields such as project id, amount, fee,
-- | deadline, status, hashes, and token information.
-- |
-- | The property uses 'genFundedDatum' to generate realistic funded datums.
-- | For each datum 'd', it:
-- | - serializes the datum with 'PlutusTx.toBuiltinData'
-- | - tries to deserialize it with 'PlutusTx.fromBuiltinData'
-- | - compares the original and decoded values using 'eqEscrowDatum'
-- |
-- | If decoding succeeds and the values are equal, the property passes.
-- |
-- | If decoding fails and returns 'Nothing', the property fails with a helpful
-- | counterexample message.
-- |
-- | This test is very important because datums are central to Plutus validators.
-- | If a datum cannot roundtrip correctly, then the off-chain and on-chain parts
-- | of the application may disagree about the contract state.
-- |
-- | For beginners, this property demonstrates that testing data encoding is
-- | just as important as testing the validator logic itself.
prop_datum_roundtrip :: QC.Property
prop_datum_roundtrip =
  QC.forAll genFundedDatum $ \d ->
    case PlutusTx.fromBuiltinData (PlutusTx.toBuiltinData d) of
      Just d' -> QC.property (eqEscrowDatum d d')
      Nothing -> QC.counterexample "EscrowDatum roundtrip decode failed" False


--------------------------------------------------------------------------------
-- Extra property tests: transition invariants
--------------------------------------------------------------------------------

-- | Checks that the 'Accept' action fails when the escrow is not in the
-- | 'Funded' state.
-- |
-- | This is a transition-invariant property. A transition invariant expresses
-- | a rule about which state changes are allowed in the contract workflow.
-- |
-- | In this case, the rule being tested is:
-- | "You should not be able to accept an escrow unless it is currently funded."
-- |
-- | The generator 'genNonFundedDatum' ensures that the starting datum is never
-- | funded. That means every generated test case is already an invalid starting
-- | point for the 'Accept' action.
-- |
-- | For each such datum 'd', the property constructs:
-- | - an output datum where 'status = Accepted'
-- | - an output value using 'lockedValue d'
-- | - a script context where the freelancer signs and the time is before the deadline
-- |
-- | The line:
-- | 'out = scriptTxOut (d { status = Accepted }) (lockedValue d)'
-- | describes the continuing script output that would result if acceptance were
-- | attempted.
-- |
-- | The context:
-- | 'mkCtx d (lockedValue d) [out] (beforeDl (deadline d)) [freelancerPkh]'
-- | models a transaction that consumes the old datum 'd' and tries to move the
-- | contract into the accepted state.
-- |
-- | Finally, 'propFails d Accept ctx' asserts that the validator must reject
-- | this attempted transition.
-- |
-- | For beginners, this property teaches an important smart-contract principle:
-- | not every action is valid in every state, and property tests can enforce
-- | these workflow rules clearly.
prop_accept_non_funded_fails :: QC.Property
prop_accept_non_funded_fails =
  QC.forAll genNonFundedDatum $ \d ->
    let out = scriptTxOut (d { status = Accepted }) (lockedValue d)
        ctx = mkCtx d (lockedValue d) [out] (beforeDl (deadline d)) [freelancerPkh]
    in propFails d Accept ctx


-- | Checks that 'SubmitWork' fails when the escrow is not in the 'Accepted' state.
-- |
-- | This property tests another workflow rule:
-- | "Work can only be submitted after the escrow has been accepted."
-- |
-- | The generator 'genNonAcceptedDatum' guarantees that the input datum is not
-- | accepted. So every test case starts in an invalid state for submission.
-- |
-- | The property also generates a random integer 'n', converts it into a
-- | byte string using 'mkBs', and uses that as the submission hash.
-- |
-- | For each generated datum 'd' and submission hash 'sub', the property builds:
-- | - an output datum with:
-- |   - 'status = Submitted'
-- |   - 'submissionHash = Just sub'
-- | - a continuing script output holding the same locked value
-- | - a context where the freelancer signs before the deadline
-- |
-- | This simulates a transaction that tries to move the escrow into the
-- | submitted state even though the starting state is not accepted.
-- |
-- | The property then calls:
-- | 'propFails d (SubmitWork sub) ctx'
-- | which means the validator is expected to reject this transaction.
-- |
-- | This test is valuable because it proves that the contract respects the
-- | intended sequence of the workflow. A user should not be able to skip steps
-- | and submit work too early.
prop_submit_non_accepted_fails :: QC.Property
prop_submit_non_accepted_fails =
  QC.forAll genNonAcceptedDatum $ \d ->
  QC.forAll (QC.arbitrary :: QC.Gen Int) $ \n ->
    let sub = mkBs n
        out = scriptTxOut (d { status = Submitted, submissionHash = Just sub }) (lockedValue d)
        ctx = mkCtx d (lockedValue d) [out] (beforeDl (deadline d)) [freelancerPkh]
    in propFails d (SubmitWork sub) ctx


-- | Checks that 'RaiseDispute' fails when the escrow is in a state where
-- | dispute raising is not allowed.
-- |
-- | This property tests the rule that disputes may only be raised from certain
-- | workflow states. The exact valid states depend on the contract design, but
-- | this property deliberately chooses datums that are known to be invalid for
-- | dispute raising.
-- |
-- | The generator 'genInvalidDisputeStateDatum' supplies either:
-- | - a funded datum
-- | - or an already disputed datum
-- |
-- | Both of these should make the dispute action invalid:
-- | - funded means the dispute is too early
-- | - disputed means the dispute has already happened
-- |
-- | For each such datum 'd', the property builds an output datum where the
-- | status is changed to 'Disputed'. It also builds a context where:
-- | - the same locked value remains
-- | - the transaction happens before the deadline
-- | - the client signs the transaction
-- |
-- | This simulates an attempt by the client to raise a dispute from a state
-- | where that transition should not be allowed.
-- |
-- | The final call to:
-- | 'propFails d RaiseDispute ctx'
-- | means that the validator is expected to reject the transaction.
-- |
-- | For beginners, this property is a clear example of how to test illegal
-- | state transitions in a contract state machine.
prop_raise_dispute_invalid_state_fails :: QC.Property
prop_raise_dispute_invalid_state_fails =
  QC.forAll genInvalidDisputeStateDatum $ \d ->
    let out = scriptTxOut (d { status = Disputed }) (lockedValue d)
        ctx = mkCtx d (lockedValue d) [out] (beforeDl (deadline d)) [clientPkh]
    in propFails d RaiseDispute ctx
--------------------------------------------------------------------------------
-- Extra property tests: mutation / conservation
--------------------------------------------------------------------------------
-- | Checks that the 'Accept' action fails if the value locked at the script
-- | is changed during the state transition.
-- |
-- | This property tests an important invariant of the escrow contract:
-- | when the freelancer accepts the job, the contract state may change,
-- | but the funds locked by the script should remain the same.
-- |
-- | The generator 'genFundedDatum' provides a valid funded escrow datum.
-- | From that datum, the property builds a deliberately incorrect output value:
-- |
-- | - 'badOutVal = lockedValue d <> adaValue 1'
-- |
-- | This means the continuing script output contains the correct locked value
-- | plus 1 extra lovelace. The operator '<>' combines values, so this creates
-- | a modified output that does not exactly match what should remain at the script.
-- |
-- | The output datum is updated to 'Accepted', which is the normal next state
-- | for a valid accept transition. However, the value is wrong on purpose.
-- |
-- | The context models a transaction where:
-- | - the current datum is 'd'
-- | - the input value is the original 'lockedValue d'
-- | - the output is the incorrect continuing output
-- | - the transaction happens before the deadline
-- | - the freelancer signs it
-- |
-- | Even though the signer and timing are correct, the validator should still
-- | reject the transaction because the locked value has been changed.
-- |
-- | This teaches a beginner an important contract rule:
-- | some transitions are only allowed if both the datum and the value are
-- | preserved correctly.
prop_accept_changed_locked_value_fails :: QC.Property
prop_accept_changed_locked_value_fails =
  QC.forAll genFundedDatum $ \d ->
    let badOutVal = lockedValue d <> adaValue 1
        out = scriptTxOut (d { status = Accepted }) badOutVal
        ctx = mkCtx d (lockedValue d) [out] (beforeDl (deadline d)) [freelancerPkh]
    in propFails d Accept ctx


-- | Checks that 'SubmitWork' fails if the value locked at the script
-- | is changed during submission.
-- |
-- | This property is similar to the previous one, but now it focuses on the
-- | transition from 'Accepted' to 'Submitted'.
-- |
-- | The generator 'genAcceptedDatum' produces a datum in the correct starting
-- | state for work submission. A random integer is then converted into a
-- | submission hash using 'mkBs', and that hash is inserted into the new datum.
-- |
-- | However, the test also creates an invalid output value:
-- |
-- | - 'badOutVal = lockedValue d <> adaValue 1'
-- |
-- | So even though the datum is updated correctly to:
-- | - 'status = Submitted'
-- | - 'submissionHash = Just sub'
-- |
-- | the amount locked at the script has been altered.
-- |
-- | The transaction context models a freelancer submitting work before the
-- | deadline, which would normally be allowed. But because the continuing output
-- | contains the wrong value, the validator is expected to reject it.
-- |
-- | This property shows that a valid action name and a valid signer are not
-- | enough. The validator also checks that the script value remains correct
-- | across transitions that are supposed to keep funds locked.
prop_submit_changed_locked_value_fails :: QC.Property
prop_submit_changed_locked_value_fails =
  QC.forAll genAcceptedDatum $ \d ->
  QC.forAll (QC.arbitrary :: QC.Gen Int) $ \n ->
    let sub = mkBs n
        badOutVal = lockedValue d <> adaValue 1
        out = scriptTxOut (d { status = Submitted, submissionHash = Just sub }) badOutVal
        ctx = mkCtx d (lockedValue d) [out] (beforeDl (deadline d)) [freelancerPkh]
    in propFails d (SubmitWork sub) ctx


-- | Checks that 'RaiseDispute' fails if the value locked at the script
-- | is changed during the transition to the disputed state.
-- |
-- | This property considers the states from which a dispute may normally be
-- | raised, namely an accepted datum or a submitted datum.
-- |
-- | The generator:
-- |
-- | 'QC.oneof [genAcceptedDatum, fmap fst genSubmittedCase]'
-- |
-- | chooses one of those valid starting situations. The test then constructs
-- | a bad continuing output where:
-- |
-- | - the datum is updated to 'Disputed'
-- | - the value becomes 'lockedValue d <> adaValue 1'
-- |
-- | This extra lovelace means the locked value is no longer preserved exactly.
-- |
-- | The context represents a client raising a dispute before the deadline,
-- | which is typically the correct signer and timing for this action.
-- | Even so, the validator should reject the transaction because the script
-- | value was changed improperly.
-- |
-- | This property reinforces the idea that preserving the locked funds is an
-- | important invariant not just for acceptance and submission, but also for
-- | dispute transitions.
prop_raise_dispute_changed_locked_value_fails :: QC.Property
prop_raise_dispute_changed_locked_value_fails =
  QC.forAll (QC.oneof [genAcceptedDatum, fmap fst genSubmittedCase]) $ \d ->
    let badOutVal = lockedValue d <> adaValue 1
        out = scriptTxOut (d { status = Disputed }) badOutVal
        ctx = mkCtx d (lockedValue d) [out] (beforeDl (deadline d)) [clientPkh]
    in propFails d RaiseDispute ctx


-- | Checks that 'Approve' fails if the transaction still leaves a continuing
-- | script output behind.
-- |
-- | Approval is expected to finish the escrow flow by paying out the locked funds.
-- | That means the script output should be fully consumed, not recreated.
-- |
-- | The generator 'genSubmittedCase' provides a submitted datum, which is the
-- | correct state for approval. The test then constructs three outputs:
-- |
-- | - a payment to the freelancer for their payout
-- | - a payment to the arbitrator for the fee
-- | - a continuing script output with the original datum and locked value
-- |
-- | That last output is the problem. By leaving a script output behind, the
-- | transaction suggests that the escrow UTxO continues to exist after approval,
-- | which should not happen if approval is meant to close the contract state.
-- |
-- | The context uses:
-- | - the client as signer
-- | - a time before the deadline
-- |
-- | Even if all payouts are otherwise correct, the continuing output should make
-- | the validator reject the transaction.
-- |
-- | This is a good example of testing not only who gets paid, but also whether
-- | the UTxO lifecycle is correct.
prop_approve_with_continuing_output_fails :: QC.Property
prop_approve_with_continuing_output_fails =
  QC.forAll genSubmittedCase $ \(d, _) ->
    let payout = payoutToFreelancer d
        outs =
          [ pubKeyTxOut freelancerPkh (adaValue payout)
          , pubKeyTxOut arbitratorPkh (adaValue (fee d))
          , scriptTxOut d (lockedValue d)
          ]
        ctx = mkCtx d (lockedValue d) outs (beforeDl (deadline d)) [clientPkh]
    in propFails d Approve ctx


-- | Checks that 'Refund' fails if the client is paid less than they are owed.
-- |
-- | This property tests a payout correctness rule. When a refund is allowed,
-- | the client should receive the full refundable amount, not less.
-- |
-- | The starting datum is chosen from either the funded or accepted state,
-- | because those are the relevant states for refunds in this contract.
-- |
-- | The outputs deliberately underpay the client:
-- |
-- | - 'amount d - 1'
-- |
-- | This means the client receives one lovelace less than the datum says they
-- | should receive.
-- |
-- | The context places the transaction after the deadline and signed by the
-- | client, which would otherwise be the correct situation for a refund.
-- | The only thing wrong is the underpayment.
-- |
-- | The validator should reject this transaction because payout rules must be
-- | exact. Even a small shortfall should not be accepted.
-- |
-- | This helps beginners see that smart contract tests often check precise
-- | value accounting, not just broad workflow states.
prop_refund_underpay_client_fails :: QC.Property
prop_refund_underpay_client_fails =
  QC.forAll (QC.oneof [genFundedDatum, genAcceptedDatum]) $ \d ->
    let outs = [pubKeyTxOut clientPkh (adaValue (amount d - 1))]
        ctx = mkCtx d (lockedValue d) outs (afterDl (deadline d)) [clientPkh]
    in propFails d Refund ctx


-- | Checks that 'Refund' fails if a continuing script output is created.
-- |
-- | A refund is expected to return the funds to the client and consume the
-- | script UTxO completely. It should not keep the escrow alive afterward.
-- |
-- | This property generates either a funded or accepted datum, then creates
-- | two outputs:
-- |
-- | - a payment returning the full amount to the client
-- | - a continuing script output with the original datum and locked value
-- |
-- | The payment to the client is correct, but the extra continuing output is not.
-- | It means the transaction tries to both refund the client and leave the
-- | escrow UTxO in existence, which should violate the contract logic.
-- |
-- | The context uses:
-- | - time after the deadline
-- | - the client as signer
-- |
-- | Since refund should terminate the script position, the validator is expected
-- | to fail this transaction.
prop_refund_with_continuing_output_fails :: QC.Property
prop_refund_with_continuing_output_fails =
  QC.forAll (QC.oneof [genFundedDatum, genAcceptedDatum]) $ \d ->
    let outs =
          [ pubKeyTxOut clientPkh (adaValue (amount d))
          , scriptTxOut d (lockedValue d)
          ]
        ctx = mkCtx d (lockedValue d) outs (afterDl (deadline d)) [clientPkh]
    in propFails d Refund ctx


-- | Checks that 'ResolveToFreelancer' fails if the arbitrator is underpaid.
-- |
-- | In a dispute resolved in favor of the freelancer, the transaction should pay:
-- | - the freelancer their expected payout
-- | - the arbitrator their full fee
-- |
-- | This property generates a disputed datum, which is the correct state for
-- | dispute resolution, and then builds outputs where:
-- |
-- | - the freelancer is paid correctly
-- | - the arbitrator is paid 'fee d - 1'
-- |
-- | So the arbitrator is underpaid by one lovelace.
-- |
-- | The transaction is modeled as happening after the deadline and signed by
-- | the arbitrator, which should otherwise be correct for resolution.
-- |
-- | The validator should still reject it because all required payouts must be
-- | made exactly. Underpaying the arbitrator is a contract violation.
-- |
-- | This property teaches that when multiple parties must be paid, every one of
-- | those payments matters for validation.
prop_resolve_to_freelancer_underpay_arbitrator_fails :: QC.Property
prop_resolve_to_freelancer_underpay_arbitrator_fails =
  QC.forAll genDisputedDatum $ \d ->
    let payout = payoutToFreelancer d
        arbPay = fee d
        outs =
          [ pubKeyTxOut freelancerPkh (adaValue payout)
          , pubKeyTxOut arbitratorPkh (adaValue (arbPay - 1))
          ]
        ctx = mkCtx d (lockedValue d) outs (afterDl (deadline d)) [arbitratorPkh]
    in propFails d ResolveToFreelancer ctx


-- | Checks that 'ResolveToClient' fails if the client is underpaid.
-- |
-- | When a dispute is resolved in favor of the client, the contract should pay
-- | the client the amount they are entitled to. This property deliberately
-- | creates a transaction that pays one lovelace less than required.
-- |
-- | The generator 'genDisputedDatum' provides a correct disputed starting state.
-- | The outputs then contain:
-- |
-- | - one payment to the client for 'amount d - 1'
-- |
-- | The transaction is signed by the arbitrator and happens after the deadline,
-- | which would otherwise match a valid resolution scenario.
-- |
-- | Because the client is underpaid, the validator should reject the transaction.
-- |
-- | This property is another example of exact financial correctness: even when
-- | the right person signs and the right branch of the workflow is taken,
-- | the contract must still verify the exact payout amount.
prop_resolve_to_client_underpay_client_fails :: QC.Property
prop_resolve_to_client_underpay_client_fails =
  QC.forAll genDisputedDatum $ \d ->
    let outs = [pubKeyTxOut clientPkh (adaValue (amount d - 1))]
        ctx = mkCtx d (lockedValue d) outs (afterDl (deadline d)) [arbitratorPkh]
    in propFails d ResolveToClient ctx


-- | Checks that 'CancelBeforeAcceptance' fails if the transaction leaves a
-- | continuing script output behind.
-- |
-- | Canceling before acceptance should return the funds to the client and close
-- | the escrow UTxO. It should not recreate the script output afterward.
-- |
-- | The property starts from a funded datum, because cancellation before
-- | acceptance is only meaningful before the freelancer has accepted the job.
-- |
-- | It then constructs two outputs:
-- | - a payment to the client for the full amount
-- | - a continuing script output with the original datum and locked value
-- |
-- | The first output is correct, but the second one violates the expected
-- | contract behavior because the escrow should be terminated, not continued.
-- |
-- | The context is before the deadline and signed by the client, which would
-- | normally be the right setting for cancellation. The continuing output is
-- | what should cause validation to fail.
prop_cancel_with_continuing_output_fails :: QC.Property
prop_cancel_with_continuing_output_fails =
  QC.forAll genFundedDatum $ \d ->
    let outs =
          [ pubKeyTxOut clientPkh (adaValue (amount d))
          , scriptTxOut d (lockedValue d)
          ]
        ctx = mkCtx d (lockedValue d) outs (beforeDl (deadline d)) [clientPkh]
    in propFails d CancelBeforeAcceptance ctx


--------------------------------------------------------------------------------
-- Properties
--------------------------------------------------------------------------------

-- | Checks the happy path for 'Accept'.
-- |
-- | This property represents the normal successful accept transition.
-- | It starts from a funded datum and constructs a continuing output where:
-- |
-- | - the datum status becomes 'Accepted'
-- | - the locked value stays unchanged
-- |
-- | The context models a transaction that:
-- | - happens before the deadline
-- | - is signed by the freelancer
-- |
-- | Since the state, value, signer, and timing all match the expected rules,
-- | the validator should approve the transaction.
-- |
-- | This kind of property is often called a "happy path" test because it checks
-- | that a valid use case succeeds, not just that invalid ones fail.
prop_accept_happy :: QC.Property
prop_accept_happy =
  QC.forAll genFundedDatum $ \d ->
    let out = scriptTxOut (d { status = Accepted }) (lockedValue d)
        ctx = mkCtx d (lockedValue d) [out] (beforeDl (deadline d)) [freelancerPkh]
    in propSucceeds d Accept ctx


-- | Checks that 'Accept' fails when signed by the wrong party.
-- |
-- | Acceptance is intended to be performed by the freelancer. This property
-- | builds a transaction that is otherwise correct, but uses the client as signer.
-- |
-- | The datum starts in the funded state, the output datum becomes accepted,
-- | and the locked value is preserved. The only problem is the signer list:
-- |
-- | - '[clientPkh]'
-- |
-- | Because authorization is wrong, the validator should reject the transaction.
-- |
-- | This property shows that validators do not only check data and time.
-- | They also enforce who is allowed to perform a given action.
prop_accept_wrong_signer_fails :: QC.Property
prop_accept_wrong_signer_fails =
  QC.forAll genFundedDatum $ \d ->
    let out = scriptTxOut (d { status = Accepted }) (lockedValue d)
        ctx = mkCtx d (lockedValue d) [out] (beforeDl (deadline d)) [clientPkh]
    in propFails d Accept ctx


-- | Checks that 'Accept' fails if the transaction creates two continuing
-- | script outputs instead of exactly one.
-- |
-- | In this contract design, accepting the escrow should produce one new script
-- | output representing the next state. Creating two continuing outputs would
-- | duplicate the contract state and should not be allowed.
-- |
-- | This property constructs two identical continuing outputs, both with:
-- | - status changed to 'Accepted'
-- | - the same locked value
-- |
-- | The signer and time are otherwise correct. The freelancer signs before the
-- | deadline. Even so, the validator should reject the transaction because the
-- | number of continuing outputs is wrong.
-- |
-- | This teaches an important state-machine concept:
-- | not only the content of outputs matters, but also how many script outputs
-- | are produced.
prop_accept_two_continuing_outputs_fails :: QC.Property
prop_accept_two_continuing_outputs_fails =
  QC.forAll genFundedDatum $ \d ->
    let out1 = scriptTxOut (d { status = Accepted }) (lockedValue d)
        out2 = scriptTxOut (d { status = Accepted }) (lockedValue d)
        ctx = mkCtx d (lockedValue d) [out1, out2] (beforeDl (deadline d)) [freelancerPkh]
    in propFails d Accept ctx


-- | Checks that submitting work succeeds before the deadline.
-- |
-- | This property represents the normal successful submission flow.
-- | It starts from an accepted datum, generates a random submission hash,
-- | and creates a new datum where:
-- |
-- | - 'status = Submitted'
-- | - 'submissionHash = Just sub'
-- |
-- | The continuing output keeps the same locked value, and the context models
-- | a transaction signed by the freelancer before the deadline.
-- |
-- | Because all required conditions are satisfied, the validator should accept
-- | the transaction.
-- |
-- | This test confirms that the contract allows the intended workflow step of
-- | submitting work at the correct time.
prop_submit_before_deadline_succeeds :: QC.Property
prop_submit_before_deadline_succeeds =
  QC.forAll genAcceptedDatum $ \d ->
  QC.forAll (QC.arbitrary :: QC.Gen Int) $ \n ->
    let sub = mkBs n
        newDat = d { status = Submitted, submissionHash = Just sub }
        out = scriptTxOut newDat (lockedValue d)
        ctx = mkCtx d (lockedValue d) [out] (beforeDl (deadline d)) [freelancerPkh]
    in propSucceeds d (SubmitWork sub) ctx


-- | Checks that submitting work fails after the deadline.
-- |
-- | This property is almost the same as the happy-path submission test, but the
-- | transaction time is changed from 'beforeDl' to 'afterDl'.
-- |
-- | That means:
-- | - the datum transition is correct
-- | - the signer is correct
-- | - the value is preserved
-- | - but the timing is wrong
-- |
-- | Because the freelancer is attempting to submit after the deadline, the
-- | validator should reject the transaction.
-- |
-- | This property demonstrates that deadlines are an essential part of contract
-- | logic, not just optional metadata.
prop_submit_after_deadline_fails :: QC.Property
prop_submit_after_deadline_fails =
  QC.forAll genAcceptedDatum $ \d ->
  QC.forAll (QC.arbitrary :: QC.Gen Int) $ \n ->
    let sub = mkBs n
        newDat = d { status = Submitted, submissionHash = Just sub }
        out = scriptTxOut newDat (lockedValue d)
        ctx = mkCtx d (lockedValue d) [out] (afterDl (deadline d)) [freelancerPkh]
    in propFails d (SubmitWork sub) ctx


-- | Checks the happy path for 'Approve'.
-- |
-- | This property tests the normal case where the client approves submitted
-- | work before the deadline.
-- |
-- | The generator 'genSubmittedCase' ensures that the datum is already in the
-- | submitted state. The outputs then pay:
-- | - the freelancer their payout
-- | - the arbitrator the fee
-- |
-- | There is no continuing script output, which means the contract is being
-- | properly closed out by distributing the funds.
-- |
-- | The transaction happens before the deadline and is signed by the client,
-- | which matches the intended authorization rule for approval.
-- |
-- | Since the payout structure, timing, and signer are all correct, the
-- | validator should accept the transaction.
prop_approve_happy :: QC.Property
prop_approve_happy =
  QC.forAll genSubmittedCase $ \(d, _) ->
    let payout = payoutToFreelancer d
        outs =
          [ pubKeyTxOut freelancerPkh (adaValue payout)
          , pubKeyTxOut arbitratorPkh (adaValue (fee d))
          ]
        ctx = mkCtx d (lockedValue d) outs (beforeDl (deadline d)) [clientPkh]
    in propSucceeds d Approve ctx


-- | Checks that 'Approve' fails if the freelancer is underpaid.
-- |
-- | This property uses 'genUnderpaySubmittedCase', which creates a submitted
-- | datum intended for testing payout failures. The outputs then pay:
-- | - the freelancer one lovelace less than their expected payout
-- | - the arbitrator their full fee
-- |
-- | The transaction is otherwise set up correctly: it happens before the
-- | deadline and is signed by the client.
-- |
-- | The validator should still reject it because approval must pay the
-- | freelancer exactly what they are owed.
-- |
-- | This property emphasizes that correctness in a financial contract means
-- | exact amounts, not approximate ones.
prop_approve_underpay_freelancer_fails :: QC.Property
prop_approve_underpay_freelancer_fails =
  QC.forAll genUnderpaySubmittedCase $ \d ->
    let payout = payoutToFreelancer d
        outs =
          [ pubKeyTxOut freelancerPkh (adaValue (payout - 1))
          , pubKeyTxOut arbitratorPkh (adaValue (fee d))
          ]
        ctx = mkCtx d (lockedValue d) outs (beforeDl (deadline d)) [clientPkh]
    in propFails d Approve ctx


-- | Checks that refund succeeds after the deadline.
-- |
-- | This property models the normal refund path. It starts from either a funded
-- | or accepted datum and creates a single payment output returning the full
-- | amount to the client.
-- |
-- | The context uses:
-- | - time after the deadline
-- | - the client as signer
-- |
-- | Since the refund is being requested at the correct time and the client is
-- | being paid the correct amount, the validator should approve the transaction.
-- |
-- | This property confirms that the timeout behavior of the escrow works as
-- | intended when the workflow has not been completed in time.
prop_refund_after_deadline_succeeds :: QC.Property
prop_refund_after_deadline_succeeds =
  QC.forAll (QC.oneof [genFundedDatum, genAcceptedDatum]) $ \d ->
    let outs = [pubKeyTxOut clientPkh (adaValue (amount d))]
        ctx = mkCtx d (lockedValue d) outs (afterDl (deadline d)) [clientPkh]
    in propSucceeds d Refund ctx


-- | Checks that refund fails before the deadline.
-- |
-- | This property uses the same general payout structure as the successful
-- | refund case, but the time is deliberately wrong.
-- |
-- | The transaction returns the full amount to the client, but it happens
-- | before the deadline rather than after it. That means the escrow has not
-- | yet timed out, so refund should not be allowed.
-- |
-- | The validator is expected to reject this transaction.
-- |
-- | This property clearly demonstrates how the same outputs can be valid or
-- | invalid depending entirely on the time range in the script context.
prop_refund_before_deadline_fails :: QC.Property
prop_refund_before_deadline_fails =
  QC.forAll (QC.oneof [genFundedDatum, genAcceptedDatum]) $ \d ->
    let outs = [pubKeyTxOut clientPkh (adaValue (amount d))]
        ctx = mkCtx d (lockedValue d) outs (beforeDl (deadline d)) [clientPkh]
    in propFails d Refund ctx


-- | Checks the happy path for raising a dispute.
-- |
-- | This property starts from a state where raising a dispute is allowed:
-- | either an accepted datum or a submitted datum.
-- |
-- | It builds a continuing output where the datum status becomes 'Disputed'
-- | and the locked value remains unchanged.
-- |
-- | The transaction is modeled as:
-- | - occurring before the deadline
-- | - signed by the client
-- |
-- | Because the action, state transition, signer, and value preservation all
-- | match the intended rules, the validator should accept the transaction.
-- |
-- | This property confirms that the contract allows the dispute pathway when
-- | the escrow is still active and the client invokes it properly.
prop_raise_dispute_happy :: QC.Property
prop_raise_dispute_happy =
  QC.forAll (QC.oneof [genAcceptedDatum, fmap fst genSubmittedCase]) $ \d ->
    let out = scriptTxOut (d { status = Disputed }) (lockedValue d)
        ctx = mkCtx d (lockedValue d) [out] (beforeDl (deadline d)) [clientPkh]
    in propSucceeds d RaiseDispute ctx


-- | Checks the happy path for resolving a dispute in favor of the freelancer.
-- |
-- | This property starts from a disputed datum, which is the correct state for
-- | arbitration. It then creates outputs paying:
-- | - the freelancer their payout
-- | - the arbitrator their fee
-- |
-- | The transaction happens after the deadline and is signed by the arbitrator.
-- | That matches the intended role of the arbitrator in dispute resolution.
-- |
-- | Since the state, signer, time, and payouts are all correct, the validator
-- | should approve the transaction.
-- |
-- | This test verifies one branch of the dispute-resolution logic.
prop_resolve_to_freelancer_happy :: QC.Property
prop_resolve_to_freelancer_happy =
  QC.forAll genDisputedDatum $ \d ->
    let payout = payoutToFreelancer d
        outs =
          [ pubKeyTxOut freelancerPkh (adaValue payout)
          , pubKeyTxOut arbitratorPkh (adaValue (fee d))
          ]
        ctx = mkCtx d (lockedValue d) outs (afterDl (deadline d)) [arbitratorPkh]
    in propSucceeds d ResolveToFreelancer ctx


-- | Checks the happy path for resolving a dispute in favor of the client.
-- |
-- | This property also starts from a disputed datum, but now the arbitrator
-- | resolves the dispute in the client's favor.
-- |
-- | The outputs contain one payment sending the full amount to the client.
-- | The context is after the deadline and signed by the arbitrator.
-- |
-- | Since this matches the expected resolution path for this action, the
-- | validator should accept the transaction.
-- |
-- | Together with the previous property, this test helps confirm that both
-- | dispute-resolution outcomes behave correctly.
prop_resolve_to_client_happy :: QC.Property
prop_resolve_to_client_happy =
  QC.forAll genDisputedDatum $ \d ->
    let outs = [pubKeyTxOut clientPkh (adaValue (amount d))]
        ctx = mkCtx d (lockedValue d) outs (afterDl (deadline d)) [arbitratorPkh]
    in propSucceeds d ResolveToClient ctx


-- | Checks the happy path for canceling before acceptance.
-- |
-- | This property models the case where the client cancels the escrow before
-- | the freelancer has accepted the job.
-- |
-- | It starts from a funded datum and creates a transaction that:
-- | - pays the full amount back to the client
-- | - happens before the deadline
-- | - is signed by the client
-- |
-- | There is no continuing script output, which means the escrow is properly
-- | closed.
-- |
-- | Since this matches the intended cancellation rule, the validator should
-- | approve the transaction.
prop_cancel_before_acceptance_happy :: QC.Property
prop_cancel_before_acceptance_happy =
  QC.forAll genFundedDatum $ \d ->
    let outs = [pubKeyTxOut clientPkh (adaValue (amount d))]
        ctx = mkCtx d (lockedValue d) outs (beforeDl (deadline d)) [clientPkh]
    in propSucceeds d CancelBeforeAcceptance ctx


-- | Checks that a thread token must be preserved across the accept transition.
-- |
-- | This property is specifically about threaded escrows. The generator
-- | 'genThreadedFundedDatum' guarantees that the starting datum contains the
-- | thread token fields.
-- |
-- | The property then builds a bad continuing output:
-- |
-- | - the datum status becomes 'Accepted'
-- | - but the value is only 'adaValue (amount d)'
-- |
-- | This is suspicious because it does not use 'lockedValue d'. If the original
-- | locked value included the thread token, replacing it with plain ADA means
-- | the token has not been preserved in the continuing output.
-- |
-- | The context otherwise looks like a normal accept transaction:
-- | - before the deadline
-- | - signed by the freelancer
-- |
-- | The validator should reject this transaction because threaded state-machine
-- | designs depend on preserving the unique thread token across transitions.
-- |
-- | This is an excellent example of a Plutus-specific invariant: sometimes the
-- | correctness of a state transition depends not only on lovelace, but also on
-- | preserving identifying tokens.
prop_thread_token_must_be_preserved :: QC.Property
prop_thread_token_must_be_preserved =
  QC.forAll genThreadedFundedDatum $ \d ->
    let badOut = scriptTxOut (d { status = Accepted }) (adaValue (amount d))
        ctx = mkCtx d (lockedValue d) [badOut] (beforeDl (deadline d)) [freelancerPkh]
    in propFails d Accept ctx


-- | Checks that a datum with an invalid fee configuration always fails.
-- |
-- | The generator 'genInvalidFeeDatum' creates datums where:
-- |
-- | - 'fee > amount'
-- |
-- | That is an impossible or inconsistent financial configuration for this
-- | escrow model. This property tests that the validator does not allow such
-- | a datum to pass even in an otherwise normal-looking accept transition.
-- |
-- | The transaction built here looks like a standard accept step:
-- | - the status changes to 'Accepted'
-- | - the locked value is preserved
-- | - the freelancer signs before the deadline
-- |
-- | But because the datum itself is internally invalid, the validator should
-- | reject it.
-- |
-- | This property teaches an important lesson:
-- | validators should not only check transitions and signatures, but also the
-- | internal consistency of the datum data they are given.
prop_invalid_fee_always_fails :: QC.Property
prop_invalid_fee_always_fails =
  QC.forAll genInvalidFeeDatum $ \d ->
    let out = scriptTxOut (d { status = Accepted }) (lockedValue d)
        ctx = mkCtx d (lockedValue d) [out] (beforeDl (deadline d)) [freelancerPkh]
    in propFails d Accept ctx
--------------------------------------------------------------------------------
-- Property test tree
--------------------------------------------------------------------------------

propertyTests :: TestTree
propertyTests =
  testGroup
    "Escrow property tests"
    [ testGroup
        "existing properties"
        [ QC.testProperty "Accept succeeds for any valid funded datum" $
            QC.withNumTests 200 prop_accept_happy
        , QC.testProperty "Accept fails for wrong signer" $
            QC.withNumTests 200 prop_accept_wrong_signer_fails
        , QC.testProperty "Accept fails with multiple continuing outputs" $
            QC.withNumTests 100 prop_accept_two_continuing_outputs_fails
        , QC.testProperty "SubmitWork succeeds before deadline" $
            QC.withNumTests 200 prop_submit_before_deadline_succeeds
        , QC.testProperty "SubmitWork fails after deadline" $
            QC.withNumTests 200 prop_submit_after_deadline_fails
        , QC.testProperty "Approve succeeds with correct payouts" $
            QC.withNumTests 200 prop_approve_happy
        , QC.testProperty "Approve fails if freelancer is underpaid" $
            QC.withNumTests 200 prop_approve_underpay_freelancer_fails
        , QC.testProperty "Refund succeeds after deadline" $
            QC.withNumTests 200 prop_refund_after_deadline_succeeds
        , QC.testProperty "Refund fails before deadline" $
            QC.withNumTests 200 prop_refund_before_deadline_fails
        , QC.testProperty "RaiseDispute succeeds from Accepted or Submitted" $
            QC.withNumTests 200 prop_raise_dispute_happy
        , QC.testProperty "ResolveToFreelancer succeeds from Disputed" $
            QC.withNumTests 200 prop_resolve_to_freelancer_happy
        , QC.testProperty "ResolveToClient succeeds from Disputed" $
            QC.withNumTests 200 prop_resolve_to_client_happy
        , QC.testProperty "CancelBeforeAcceptance succeeds from Funded" $
            QC.withNumTests 200 prop_cancel_before_acceptance_happy
        , QC.testProperty "Thread token cannot be dropped" $
            QC.withNumTests 100 prop_thread_token_must_be_preserved
        , QC.testProperty "Invalid fee datum always fails" $
            QC.withNumTests 100 prop_invalid_fee_always_fails
        ]

    , testGroup
        "roundtrip properties"
        [ QC.testProperty "EscrowStatus builtin-data roundtrip" $
            QC.withNumTests 100 prop_status_roundtrip
        , QC.testProperty "EscrowAction builtin-data roundtrip" $
            QC.withNumTests 100 prop_action_roundtrip
        , QC.testProperty "EscrowDatum builtin-data roundtrip" $
            QC.withNumTests 100 prop_datum_roundtrip
        ]

    , testGroup
        "transition invariants"
        [ QC.testProperty "Accept fails from non-Funded states" $
            QC.withNumTests 150 prop_accept_non_funded_fails
        , QC.testProperty "SubmitWork fails from non-Accepted states" $
            QC.withNumTests 150 prop_submit_non_accepted_fails
        , QC.testProperty "RaiseDispute fails from invalid states" $
            QC.withNumTests 150 prop_raise_dispute_invalid_state_fails
        ]

    , testGroup
        "mutation and conservation"
        [ QC.testProperty "Accept fails if locked value changes" $
            QC.withNumTests 150 prop_accept_changed_locked_value_fails
        , QC.testProperty "SubmitWork fails if locked value changes" $
            QC.withNumTests 150 prop_submit_changed_locked_value_fails
        , QC.testProperty "RaiseDispute fails if locked value changes" $
            QC.withNumTests 150 prop_raise_dispute_changed_locked_value_fails
        , QC.testProperty "Approve fails if a continuing output remains" $
            QC.withNumTests 120 prop_approve_with_continuing_output_fails
        , QC.testProperty "Refund fails if client is underpaid" $
            QC.withNumTests 150 prop_refund_underpay_client_fails
        , QC.testProperty "Refund fails if a continuing output remains" $
            QC.withNumTests 120 prop_refund_with_continuing_output_fails
        , QC.testProperty "ResolveToFreelancer fails if arbitrator is underpaid" $
            QC.withNumTests 150 prop_resolve_to_freelancer_underpay_arbitrator_fails
        , QC.testProperty "ResolveToClient fails if client is underpaid" $
            QC.withNumTests 150 prop_resolve_to_client_underpay_client_fails
        , QC.testProperty "CancelBeforeAcceptance fails if a continuing output remains" $
            QC.withNumTests 120 prop_cancel_with_continuing_output_fails
        ]
    ]
