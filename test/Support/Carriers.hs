{- |
Module      : Support.Carriers
Description : Outputs that carry a reference script or a datum, as the specs build them
License     : Apache-2.0

What an output of the wallet can carry besides its value: a native or a
Plutus reference script, an inline datum or a datum hash. The Plutus
script is a few bytes the fake chain does not run.
-}
module Support.Carriers
    ( nativeScript
    , plutusScript
    , carriedDatum
    , withNativeScript
    , withPlutusScript
    , withInlineDatum
    , withDatumHash
    ) where

import Cardano.Crypto.DSIGN (deriveVerKeyDSIGN)
import Cardano.Ledger.Api.Scripts.Data
    ( Data (..)
    , Datum (..)
    , dataToBinaryData
    , hashData
    )
import Cardano.Ledger.Api.Tx.Out
    ( TxOut
    , datumTxOutL
    , referenceScriptTxOutL
    )
import Cardano.Ledger.BaseTypes (StrictMaybe (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Conway.Scripts
    ( AlonzoScript (..)
    , PlutusScript (..)
    )
import Cardano.Ledger.Core (Script, fromNativeScript)
import Cardano.Ledger.Keys (VKey (..), coerceKeyRole, hashKey)
import Cardano.Ledger.Plutus.Language (Plutus (..), PlutusBinary (..))
import Cardano.Ledger.Shelley.Scripts (mkRequireSignature)
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Lens.Micro ((&), (.~))
import PlutusCore.Data qualified as PLC
import Support.Ledger (fixedKey)

nativeScript :: Script ConwayEra
nativeScript =
    fromNativeScript
        ( mkRequireSignature
            ( coerceKeyRole
                (hashKey (VKey (deriveVerKeyDSIGN fixedKey)))
            )
        )

-- | A Plutus V3 script by its bytes: the fake chain does not run it.
plutusScript :: Script ConwayEra
plutusScript =
    PlutusScript
        ( ConwayPlutusV3
            (Plutus (PlutusBinary (SBS.toShort (BS.replicate 96 7))))
        )

-- | The datum an output carries.
carriedDatum :: Data ConwayEra
carriedDatum = Data (PLC.I 42)

withNativeScript
    , withPlutusScript
    , withInlineDatum
    , withDatumHash
        :: TxOut ConwayEra -> TxOut ConwayEra
withNativeScript out = out & referenceScriptTxOutL .~ SJust nativeScript
withPlutusScript out = out & referenceScriptTxOutL .~ SJust plutusScript
withInlineDatum out = out & datumTxOutL .~ Datum (dataToBinaryData carriedDatum)
withDatumHash out = out & datumTxOutL .~ DatumHash (hashData carriedDatum)
