{-# LANGUAGE DataKinds #-}
{-# LANGUAGE PatternSynonyms #-}

{- |
Module      : Cardano.Wallet.Tools.Ledger.NetFlow
Description : Who a transaction takes value from and who it gives it to
Copyright   : (c) Paolo Veronelli, 2026
License     : Apache-2.0

The net flow of a transaction by owner, computed from its body and from
the outputs its spending inputs reference, and from nothing else. An owner
is a payment credential, a Byron address or the reward account a
withdrawal takes from. What the ledger holds or returns as a deposit, what
is minted or burned and what the body does not account for are kept apart
from the owners, so that no difference is folded into one of them.

No name is known here and nothing is spelled. The collateral, which the
ledger takes instead of this flow when a script fails, is no part of it.
-}
module Cardano.Wallet.Tools.Ledger.NetFlow
    ( -- * Owners
      Owner (..)
    , OwnerFlow (..)
    , Amounts (..)
    , netAda
    , netTokens

      -- * A transaction's flow
    , NetFlow (..)
    , netFlow
    ) where

import Cardano.Ledger.Address
    ( AccountAddress
    , Addr (..)
    , Withdrawals (..)
    )
import Cardano.Ledger.Api.Tx.Body
    ( certsTxBodyL
    , feeTxBodyL
    , inputsTxBodyL
    , mintTxBodyL
    , outputsTxBodyL
    , proposalProceduresTxBodyL
    , treasuryDonationTxBodyL
    , withdrawalsTxBodyL
    )
import Cardano.Ledger.Api.Tx.Cert (pattern RegPoolTxCert)
import Cardano.Ledger.Api.Tx.Out (TxOut, addrTxOutL, valueTxOutL)
import Cardano.Ledger.BaseTypes (StrictMaybe (..))
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Conway.Governance (ProposalProcedure (..))
import Cardano.Ledger.Conway.TxCert
    ( ConwayDelegCert (..)
    , ConwayGovCert (..)
    , ConwayTxCert (..)
    )
import Cardano.Ledger.Core (TopTx, TxBody, TxCert)
import Cardano.Ledger.Credential (Credential)
import Cardano.Ledger.Keys (KeyRole (..))
import Cardano.Ledger.Mary.Value
    ( AssetName
    , MaryValue (..)
    , MultiAsset (..)
    , PolicyID
    )
import Cardano.Ledger.TxIn (TxIn)
import Data.Foldable (toList)
import Data.List (nub, partition)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Lens.Micro ((^.))

-- | Whose value a line is about.
data Owner
    = -- | the addresses that have one payment credential
      PaymentOwner (Credential Payment)
    | -- | a Byron address, which has no payment credential
      ByronOwner Addr
    | -- | the reward account a withdrawal takes from
      RewardOwner AccountAddress
    deriving stock (Eq, Ord, Show)

-- | Lovelace and raw quantities of tokens; no quantity is zero.
data Amounts = Amounts
    { lovelaces :: Integer
    , tokens :: Map (PolicyID, AssetName) Integer
    }
    deriving stock (Eq, Show)

instance Semigroup Amounts where
    Amounts a x <> Amounts b y = Amounts (a + b) (plus x y)

instance Monoid Amounts where
    mempty = Amounts 0 Map.empty

-- | What one owner spends and receives.
data OwnerFlow = OwnerFlow
    { owner :: Owner
    , addresses :: [Addr]
    -- ^ its distinct addresses in the order they first appear; none for a
    -- reward account
    , spent :: Amounts
    , received :: Amounts
    , feePayer :: Bool
    -- ^ whether it alone pays exactly the fee and no token of it changes
    }
    deriving stock (Eq, Show)

-- | What an owner gains, negative when it loses.
netAda :: OwnerFlow -> Integer
netAda flow = lovelaces (received flow) - lovelaces (spent flow)

-- | What each token of an owner changes by; a token that does not is left out.
netTokens :: OwnerFlow -> Map (PolicyID, AssetName) Integer
netTokens flow =
    plus (tokens (received flow)) (negate <$> tokens (spent flow))

-- | The flow of a transaction whose spending inputs are all known.
data NetFlow = NetFlow
    { owners :: [OwnerFlow]
    -- ^ in the order of first appearance in the inputs, then the
    -- withdrawals, then the outputs; the fee payer last
    , heldDeposits :: Integer
    -- ^ the deposits the body states the ledger holds
    , returnedDeposits :: Integer
    -- ^ the deposits the body states the ledger returns
    , mint :: Map (PolicyID, AssetName) Integer
    , unaccounted :: Integer
    -- ^ lovelace that goes in and, by what the body states, does not come
    -- out; negative when it is the other way round
    , hidesDeposit :: Bool
    -- ^ whether a certificate takes or returns a deposit it does not state
    , unaccountedTokens :: Map (PolicyID, AssetName) Integer
    -- ^ the same for each token
    }
    deriving stock (Eq, Show)

{- | The flow of a body, from the outputs its spending inputs reference:
nothing when one of them is not among those given, since a net of what is
left would be false.
-}
netFlow
    :: Map TxIn (TxOut ConwayEra)
    -> TxBody TopTx ConwayEra
    -> Maybe NetFlow
netFlow resolved body = do
    inputs <-
        traverse
            (`Map.lookup` resolved)
            (toList (body ^. inputsTxBodyL))
    let outputs = toList (body ^. outputsTxBodyL)
        Withdrawals withdrawals = body ^. withdrawalsTxBodyL
        entries =
            map (spending . entry) inputs
                <> [ (RewardOwner account, ([], (Amounts taken Map.empty, mempty)))
                   | (account, Coin taken) <- Map.toAscList withdrawals
                   , taken /= 0
                   ]
                <> map (receiving . entry) outputs
        held =
            sum (map fst stated)
                + sum
                    [ deposit
                    | ProposalProcedure{pProcDeposit = Coin deposit} <-
                        toList (body ^. proposalProceduresTxBodyL)
                    ]
        returned = sum (map snd stated)
        certificates = toList (body ^. certsTxBodyL)
        stated = map statedDeposit certificates
        MultiAsset minted = body ^. mintTxBodyL
        mintMap = quantities minted
        Coin fee = body ^. feeTxBodyL
        Coin donation = body ^. treasuryDonationTxBodyL
        flows = ownerFlows entries
        paysOnlyFee flow =
            netAda flow == negate fee && Map.null (netTokens flow)
        total side = foldMap (side . snd . snd) entries
        into = total fst
        outOf = total snd
    pure
        NetFlow
            { owners = markPayer paysOnlyFee flows
            , heldDeposits = held
            , returnedDeposits = returned
            , mint = mintMap
            , unaccounted =
                lovelaces into
                    + returned
                    - lovelaces outOf
                    - fee
                    - donation
                    - held
            , hidesDeposit = any takesUnstated certificates
            , unaccountedTokens =
                plus
                    (plus (tokens into) mintMap)
                    (negate <$> tokens outOf)
            }
  where
    entry out = (ownerOf address, address, amounts)
      where
        address = out ^. addrTxOutL
        MaryValue (Coin lovelace) (MultiAsset assets) = out ^. valueTxOutL
        amounts = Amounts lovelace (quantities assets)
    spending (who, address, amounts) =
        (who, ([address], (amounts, mempty)))
    receiving (who, address, amounts) =
        (who, ([address], (mempty, amounts)))

-- | The owner of an address: its payment credential, or itself.
ownerOf :: Addr -> Owner
ownerOf = \case
    Addr _ credential _ -> PaymentOwner credential
    address@AddrBootstrap{} -> ByronOwner address

-- | The quantities by policy and asset name, without the zeros.
quantities
    :: Map PolicyID (Map AssetName Integer)
    -> Map (PolicyID, AssetName) Integer
quantities byPolicy =
    Map.fromList
        [ ((policy, name), n)
        | (policy, named) <- Map.toList byPolicy
        , (name, n) <- Map.toList named
        , n /= 0
        ]

-- | The sum of two quantities of tokens, without the zeros.
plus
    :: (Ord k)
    => Map k Integer
    -> Map k Integer
    -> Map k Integer
plus x y = Map.filter (/= 0) (Map.unionWith (+) x y)

{- | One flow for each owner, in the order the owners first appear, with
the distinct addresses of each in the order they appear.
-}
ownerFlows :: [(Owner, ([Addr], (Amounts, Amounts)))] -> [OwnerFlow]
ownerFlows entries =
    [ OwnerFlow who (nub seen) out back False
    | who <- nub (map fst entries)
    , Just (seen, (out, back)) <- [Map.lookup who summed]
    ]
  where
    summed = Map.fromListWith (flip (<>)) entries

-- | Mark the only owner that fits, when exactly one does, and put it last.
markPayer :: (OwnerFlow -> Bool) -> [OwnerFlow] -> [OwnerFlow]
markPayer fits flows = case partition fits flows of
    ([payer], others) -> others <> [payer{feePayer = True}]
    _ -> flows

-- | The deposit a certificate states the ledger holds, and the one it returns.
statedDeposit :: TxCert ConwayEra -> (Integer, Integer)
statedDeposit = \case
    ConwayTxCertDeleg (ConwayRegCert _ (SJust (Coin d))) -> (d, 0)
    ConwayTxCertDeleg (ConwayRegDelegCert _ _ (Coin d)) -> (d, 0)
    ConwayTxCertDeleg (ConwayUnRegCert _ (SJust (Coin r))) -> (0, r)
    ConwayTxCertGov (ConwayRegDRep _ (Coin d) _) -> (d, 0)
    ConwayTxCertGov (ConwayUnRegDRep _ (Coin r)) -> (0, r)
    _ -> (0, 0)

{- | Whether a certificate takes or returns a deposit whose amount only the
ledger's state says: a registration or deregistration that states none, and
a pool registration, which takes one the first time.
-}
takesUnstated :: TxCert ConwayEra -> Bool
takesUnstated = \case
    RegPoolTxCert _ -> True
    ConwayTxCertDeleg (ConwayRegCert _ SNothing) -> True
    ConwayTxCertDeleg (ConwayUnRegCert _ SNothing) -> True
    _ -> False
