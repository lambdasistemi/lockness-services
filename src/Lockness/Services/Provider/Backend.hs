{- |
Module      : Lockness.Services.Provider.Backend
Description : The seam's provider interface served in process over the store
License     : Apache-2.0

One function for each operation of the seam; each answers from one read
of the provider's store or refuses.
-}
module Lockness.Services.Provider.Backend
    ( Backend (..)
    , newBackend
    ) where

import Data.Text qualified as T
import Data.Word (Word64)
import Lockness.Seam.Objects
import Lockness.Seam.Provider (Provider (..))
import Lockness.Services.Provider.Store (ProviderStore)

-- | The provider and the store the follower must write through.
data Backend = Backend
    { backendStore :: ProviderStore
    -- ^ the store as the follower writes it: the moves of the chain are noted
    , backendProvider :: Provider
    -- ^ the seam's provider interface over that store
    }

-- | A backend over a store; the clock gives seconds.
newBackend :: Network -> IO Word64 -> ProviderStore -> IO Backend
newBackend _ _ store =
    pure (Backend store provider)
  where
    no :: a -> IO (Either Refusal b)
    no _ =
        pure
            (Left (RefuseUnavailable (UnavailableRefusal (T.pack "not yet"))))
    provider =
        Provider
            { providerOutputs = no
            , providerProtocolParameters = no
            , providerNetworkTime = no
            , providerScriptRegistered = no
            , providerMintRecord = no
            , providerHistory = no
            , providerInclusion = no
            , providerTransactions = no
            , providerLineage = no
            , providerTip = no
            , providerServedNetwork = no
            , providerProfile = no
            , providerPoints = no
            }
