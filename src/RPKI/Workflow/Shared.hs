{-# LANGUAGE StrictData #-}

{- | The state the workflow threads share with each other: what is running,
     what has been discovered and what still needs validating.
-}
module RPKI.Workflow.Shared where

import           Control.Concurrent.STM
import           Control.Exception               (finally)
import           Control.Monad
import           Control.Monad.IO.Class
import           Control.Lens
import           GHC.Generics

import           Data.Foldable                   (for_)
import           Data.Hourglass                  (Seconds)
import           Data.Map.Strict                 (Map)
import qualified Data.Map.Strict                 as Map
import           Data.String.Interpolate.IsString

import           RPKI.AppContext
import           RPKI.Config                     (wholeValidationEvery)
import           RPKI.Domain
import           RPKI.Fetch.Fetch
import           RPKI.Logging
import           RPKI.Metrics.Prometheus
import           RPKI.TAL
import           RPKI.Time
import           RPKI.Validation.TopDown.Bucket  (ValidationRequest (..))
import           RPKI.Workflow.Task


data WorkflowShared = WorkflowShared { 
        -- Currently running tasks, it is needed to keep track which 
        -- tasks can run parallel to each other and avoid race conditions.
        runningTasks :: Tasks,

        -- It's just handy to avoid passing this one as a parameter the whole time
        prometheusMetrics :: PrometheusMetrics,

        -- Looping fetcher threads
        fetchers :: Fetchers,

        -- Looping fetcher threads
        lastFqdnFetch :: TVar (Map FQDN Instant),

        -- TAs to validate on the next round, and how: e.g. the CAs that 
        -- changed because repositories they use have been fetched.
        tasToValidate :: TVar (Map TaName ValidationRequest),

        -- When each TA is to be revalidated at the latest (see `revalidateWhenDue`)
        nextValidation :: TVar (Map TaName Due),

        -- How many CAs the latest validation of each TA found that nothing
        -- had been fetched for, with publication points still to be tried
        pendingCas :: TVar (Map TaName Int),

        tals :: [TAL]
    }
    deriving stock (Generic)


withWorkflowShared :: AppContext
                    -> PrometheusMetrics 
                    -> [TAL]
                    -> (WorkflowShared -> IO b) 
                    -> IO b
withWorkflowShared AppContext {..} prometheusMetrics tals f = do
    Now now <- thisInstant
    shared <- liftIO $ atomically $ do 
        runningTasks   <- newRunningTasks
        fetchers       <- newFetchers config (appState ^. #fetcheables)
        tasToValidate  <- newTVar mempty
        lastFqdnFetch  <- newTVar mempty
        -- Also the TAs that won't be validated until something asks for it, 
        -- e.g. the ones without a TA certificate yet
        nextValidation <- newTVar $ Map.fromList 
            [ (getTaName tal, dueFirst (wholeValidationEvery config) now) 
            | tal <- tals ]
        pendingCas     <- newTVar mempty
        pure WorkflowShared {..}

    f shared `finally` liftIO (stopAllFetchers (shared ^. #fetchers))


-- | Ask the validation loop to (re)validate these TAs on its next round. 
-- This is the one signal the whole triggered-validation design turns on: 
-- fetches that found updates, TA certificates that changed and objects 
-- that expire or become valid all end up here. A TA asked for twice is
-- validated as both ask.
requestRevalidation :: MonadIO m => TVar (Map TaName ValidationRequest) -> Map TaName ValidationRequest -> m ()
requestRevalidation tasToValidate requests =
    liftIO $ atomically $ modifyTVar' tasToValidate (Map.unionWith (<>) requests)


-- | When a TA is to be revalidated at the latest, unless something asks for 
-- it before:
--
--  * the CAs whose objects expire or become valid, right after the first of 
--    them does;
--  * all of it, once it hasn't been validated whole for `wholeValidationEvery`. 
--
-- The latter is in case something that should have asked for a revalidation 
-- didn't, so that the payloads of a TA are never older than that. Only a run 
-- of the whole TA moves it (Phase 4): a busy TA is validated in part after 
-- every fetch, and would otherwise never be validated whole.
data Due = Due {
        periodic       :: Instant,
        validityChange :: Maybe Instant
    }
    deriving stock (Show, Eq, Ord, Generic)

-- | A TA that hasn't been validated yet
dueFirst :: Seconds -> Instant -> Due
dueFirst interval now = Due (momentAfter now interval) Nothing

dueAt :: Due -> Instant
dueAt d = maybe d.periodic (min d.periodic) d.validityChange

-- | When a TA that was validated at the moment is due next, wholly or in part
dueAfterValidation :: Seconds -> Instant -> Bool -> EarliestValidityChange -> Due -> Due
dueAfterValidation interval validatedAt whole (EarliestValidityChange change) before = 
    Due {
        periodic       = periodic,
        -- The periodic validation is of all of it
        validityChange = if change < periodic then Just change else Nothing
    }
  where
    periodic | whole     = momentAfter validatedAt interval
             | otherwise = before.periodic


-- | Revalidate every TA when it's due.
--
-- Every validation of a TA replaces its validity change, and since in practice
-- it keeps receding into the future, as objects are re-issued and as the TA is
-- validated because of fetches, most of these moments never come. So there's 
-- one thread for all TAs: it waits for the first moment and starts over 
-- whenever any of them changes. A TA whose periodic moment has come is due 
-- again an interval later, in case its validation fails; one whose validity 
-- change has come is due again when a validation says. A validation that 
-- doesn't fail replaces that.
revalidateWhenDue :: AppLogger
                  -> Seconds
                  -> TVar (Map TaName Due)
                  -> TVar (Map TaName ValidationRequest)
                  -> IO ()
revalidateWhenDue logger interval nextValidation tasToValidate = forever $ do
    Now now <- thisInstant
    (requests, waiting) <- atomically $ do
        dues <- readTVar nextValidation
        let requests = Map.mapMaybe (requestAt now) dues
            waiting  = Map.mapWithKey (\ta d -> if ta `Map.member` requests then afterRequest now d else d) dues
        writeTVar nextValidation waiting
        pure (Map.intersectionWith (,) requests dues, waiting)

    for_ (Map.toList requests) $ \case
        (taName, (ValidateWhole, Due { periodic = moment })) ->
            logDebug logger [i|#{taName} was due for its periodic revalidation at #{moment}, will revalidate it whole.|]
        (taName, (_, Due { validityChange = Just moment })) ->
            logDebug logger $ [i|An object of #{taName} expired or became valid at #{moment}, |] <> 
                              [i|will revalidate the CAs that changed.|]
        _ -> 
            pure ()
    requestRevalidation tasToValidate $ fmap fst requests

    -- Until the first of the moments, or until the moments change. It doesn't
    -- sleep for longer than an hour, the clock can jump or the machine sleep.
    let untilFirst = minimum $ maxWait : [ microsecondsBetween now (dueAt d) | d <- Map.elems waiting ]
    timeIsUp <- registerDelay untilFirst
    atomically $ do
        up    <- readTVar timeIsUp
        moved <- (/= waiting) <$> readTVar nextValidation
        unless (up || moved) retry
  where
    -- The CAs whose objects expire or become valid are found from their 
    -- buckets (decision 6), the periodic validation is of the whole TA
    requestAt now d
        | d.periodic < now                     = Just ValidateWhole
        | maybe False (< now) d.validityChange = Just ValidateChanged
        | otherwise                            = Nothing

    afterRequest now d
        | d.periodic < now = dueFirst interval now
        | otherwise        = d { validityChange = Nothing }

    maxWait = 3600 * 1_000_000
