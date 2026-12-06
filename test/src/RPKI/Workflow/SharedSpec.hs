{-# LANGUAGE OverloadedStrings #-}

module RPKI.Workflow.SharedSpec where

import           Control.Concurrent
import           Control.Concurrent.Async
import           Control.Concurrent.STM
import           Control.Lens             ((&), (.~))
import           Control.Monad

import           Data.Map.Strict          (Map)
import qualified Data.Map.Strict          as Map

import           Data.Hourglass           (Seconds (..))

import           Test.Tasty
import qualified Test.Tasty.HUnit         as HU

import           RPKI.Config
import           RPKI.Domain
import           RPKI.Logging
import           RPKI.Time
import           RPKI.Validation.TopDown.Bucket (ValidationRequest (..))
import           RPKI.Workflow.Shared


revalidationOnExpirySpec :: TestTree
revalidationOnExpirySpec = testGroup "Revalidation when TAs are due" [
        HU.testCase "Revalidates the CAs that changed right after the first object expires" shouldRevalidateOnExpiry,
        HU.testCase "Doesn't revalidate when the expiration time moves on" shouldNotRevalidateForOldExpiration,
        HU.testCase "Revalidates when validations find the same expiration time again" shouldRevalidateForSameExpiration,
        HU.testCase "Revalidates whole again an interval later, unless a validation tells otherwise" shouldRevalidatePeriodically,
        HU.testCase "Is due at the first object to expire, or an interval after the validation" shouldBeDueAfterValidation,
        HU.testCase "Is due whole an interval after the last validation of all of it" shouldBeDueAfterPartialValidation,
        HU.testCase "Is validated whole less often when it can be validated in part" shouldValidateWholeLessOften
    ]


shouldRevalidateOnExpiry :: HU.Assertion
shouldRevalidateOnExpiry = withDueLoop 3600 $ \nextValidation tasToValidate -> do
    expiresAt <- inSeconds 1
    later     <- inSeconds 3000
    atomically $ writeTVar nextValidation $ 
        Map.fromList [(ripe, Due later (Just expiresAt)), (arin, Due later Nothing)]

    early <- revalidatedWithin 500_000 tasToValidate ripe
    HU.assertBool "Not before the object expires" (not early)

    revalidated <- revalidatedWithin 3_000_000 tasToValidate ripe
    HU.assertBool "After the object expired" revalidated
    requested <- Map.lookup ripe <$> readTVarIO tasToValidate
    HU.assertEqual "The CAs that changed" (Just ValidateChanged) requested

    left <- readTVarIO nextValidation
    HU.assertEqual "The TA is due whole when it was, and for the validity of its objects when a validation says"
        (Just $ Due later Nothing) (Map.lookup ripe left)
    HU.assertEqual "The other TA isn't due yet" (Just $ Due later Nothing) (Map.lookup arin left)


shouldNotRevalidateForOldExpiration :: HU.Assertion
shouldNotRevalidateForOldExpiration = withDueLoop 3600 $ \nextValidation tasToValidate -> do
    soon  <- inSeconds 1
    later <- inSeconds 3600
    atomically $ writeTVar nextValidation $ Map.singleton ripe (Due later (Just soon))
    -- A validation found that the object is re-issued
    atomically $ modifyTVar' nextValidation $ Map.union $ Map.singleton ripe (Due later (Just later))

    revalidated <- revalidatedWithin 2_000_000 tasToValidate ripe
    HU.assertBool "Not at the old expiration time" (not revalidated)


-- That's how it used to go wrong: the same expiration time from a
-- validation after another one was taken as already scheduled.
shouldRevalidateForSameExpiration :: HU.Assertion
shouldRevalidateForSameExpiration = withDueLoop 3600 $ \nextValidation tasToValidate -> do
    expiresAt <- inSeconds 2
    later     <- inSeconds 3600
    atomically $ writeTVar nextValidation $ Map.singleton ripe (Due later (Just expiresAt))
    threadDelay 500_000
    atomically $ modifyTVar' nextValidation $ Map.union $ Map.singleton ripe (Due later (Just expiresAt))

    revalidated <- revalidatedWithin 4_000_000 tasToValidate ripe
    HU.assertBool "After the object expired" revalidated


-- E.g. the validation failed, then nothing replaces the moment
shouldRevalidatePeriodically :: HU.Assertion
shouldRevalidatePeriodically = withDueLoop 1 $ \nextValidation tasToValidate -> do
    soon <- inSeconds 0
    atomically $ writeTVar nextValidation $ Map.singleton ripe (Due soon Nothing)

    first_ <- revalidatedWithin 1_000_000 tasToValidate ripe
    HU.assertBool "When it's due" first_
    atomically $ writeTVar tasToValidate mempty

    early <- revalidatedWithin 500_000 tasToValidate ripe
    HU.assertBool "Not before the interval" (not early)

    again <- revalidatedWithin 2_500_000 tasToValidate ripe
    HU.assertBool "Again an interval later" again
    requested <- Map.lookup ripe <$> readTVarIO tasToValidate
    HU.assertEqual "The whole TA" (Just ValidateWhole) requested


shouldBeDueAfterValidation :: HU.Assertion
shouldBeDueAfterValidation = do
    let validatedAt = Instant 0
        inSeconds_ s = momentAfter validatedAt s
        before = Due (inSeconds_ 100) Nothing
    HU.assertEqual "An object expires before the interval is over"
        (Due (inSeconds_ 900) (Just $ inSeconds_ 600))
        (dueAfterValidation 900 validatedAt True (EarliestValidityChange $ inSeconds_ 600) before)
    HU.assertEqual "Nothing changes before the interval is over"
        (Due (inSeconds_ 900) Nothing)
        (dueAfterValidation 900 validatedAt True (EarliestValidityChange $ inSeconds_ 3600) before)
    HU.assertEqual "Nothing ever changes"
        (Due (inSeconds_ 900) Nothing)
        (dueAfterValidation 900 validatedAt True mempty before)


-- A TA validated in part after every fetch is still validated whole
shouldBeDueAfterPartialValidation :: HU.Assertion
shouldBeDueAfterPartialValidation = do
    let validatedAt = Instant 0
        inSeconds_ s = momentAfter validatedAt s
        before = Due (inSeconds_ 100) (Just $ inSeconds_ 50)
    HU.assertEqual "The periodic moment stays, the validity change is the run's"
        (Due (inSeconds_ 100) (Just $ inSeconds_ 60))
        (dueAfterValidation 900 validatedAt False (EarliestValidityChange $ inSeconds_ 60) before)
    HU.assertEqual "A validity change after the periodic moment is part of the periodic validation"
        (Due (inSeconds_ 100) Nothing)
        (dueAfterValidation 900 validatedAt False (EarliestValidityChange $ inSeconds_ 600) before)


-- The loop running, with the moments it waits for 
-- and the TAs it asks to revalidate.
withDueLoop :: Seconds -> (TVar (Map TaName Due) -> TVar (Map TaName ValidationRequest) -> IO a) -> IO a
withDueLoop interval f =
    withLogger (newLogConfig ErrorL MainLog) $ \logger -> do
        nextValidation <- newTVarIO mempty
        tasToValidate  <- newTVarIO mempty
        withAsync (revalidateWhenDue logger interval nextValidation tasToValidate) $ \_ ->
            f nextValidation tasToValidate

inSeconds :: Seconds -> IO Instant
inSeconds seconds = do
    Now now <- thisInstant
    pure $ momentAfter now seconds

-- Whether the TA is asked to be revalidated within the time
revalidatedWithin :: Int -> TVar (Map TaName ValidationRequest) -> TaName -> IO Bool
revalidatedWithin microseconds tasToValidate taName = do
    timeIsUp <- registerDelay microseconds
    atomically $ do
        requested <- Map.member taName <$> readTVar tasToValidate
        up        <- readTVar timeIsUp
        unless (requested || up) retry
        pure requested

ripe, arin :: TaName
ripe = TaName "ripe"
arin = TaName "arin"


-- | Phase 5.2: the runs between the whole ones can be partial, so the whole 
-- ones can be further apart
shouldValidateWholeLessOften :: HU.Assertion
shouldValidateWholeLessOften = do
    let config = defaultConfig 
            & #proverRunMode .~ ServerMode
            & #validationConfig . #validationAlgorithm .~ Incremental
            & #validationConfig . #partialValidation .~ True
            & #validationConfig . #revalidationInterval .~ Seconds 900
            & #validationConfig . #wholeValidationInterval .~ Seconds 3600
    HU.assertEqual "With partial validation" 
        (Seconds 3600) (wholeValidationEvery config)
    HU.assertEqual "With partial validation off" 
        (Seconds 900) (wholeValidationEvery $ config & #validationConfig . #partialValidation .~ False)
    HU.assertEqual "Without shortcuts to keep CAs with" 
        (Seconds 900) (wholeValidationEvery $ config & #validationConfig . #validationAlgorithm .~ FullEveryIteration)
    HU.assertEqual "In the one-off mode" 
        (Seconds 900) (wholeValidationEvery $ config & #proverRunMode .~ OneOffMode "vrps.csv")
