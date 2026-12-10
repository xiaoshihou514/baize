{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}

module TypeSafety where

import Baize.Api (ApiKind (..), ApiWitness (..))
import Baize.EventStream
import Baize.Types (Model (..), ModelFields)
import Data.Coerce (coerce)

start :: Sink 'Pending -> IO (Sink 'Open)
start = emitStart

readStart :: EventStream 'Pending -> IO PendingStep
readStart = awaitStart

knownModel :: ModelFields -> Model 'OpenAICompletions
knownModel = KnownModel WOpenAICompletions Nothing

equalModels :: Model api -> Model api -> Bool
equalModels = (==)

samePhase :: Sink 'Open -> Sink 'Open
samePhase = coerce

#ifdef BAD_SINK
skipStart :: Sink 'Pending -> Sink 'Open
skipStart = coerce
#endif

#ifdef BAD_STREAM
skipAwaitStart :: EventStream 'Pending -> EventStream 'Open
skipAwaitStart = coerce
#endif

#ifdef BAD_MODEL
unnamedCustom :: ModelFields -> Model 'CustomApi
unnamedCustom = KnownModel WCustomApi Nothing
#endif
