{-# LANGUAGE DataKinds #-}

{- |
Module      : Support.SignViewFlow
Description : Producers and oracles for the specs of the first lines
License     : Apache-2.0

The transactions the specs of the net flow by owner read, and what they
compare the view against. A transaction is described as what it spends,
what it pays and what else moves value; the outputs it spends are made by
producing transactions that a version 2 bundle carries. How the view
spells an amount, an address or a token is written here, independently of
the view, and the figures of a rendered block are read back line by line.
-}
module Support.SignViewFlow
    ( -- * Owners
      keyAt
    , stakedAt
    , scriptAt
    , byronAt
    , spelled
    , stakeSpelled
    , unnamed
    , unnamedRewards

      -- * Tokens
    , Token
    , token
    , tokenId
    , paying

      -- * A transaction and what it spends
    , World (..)
    , emptyWorld
    , worldTarget
    , worldBundle
    , worldView
    , onMagic
    , mainnetNumber

      -- * How the view spells figures
    , grouped
    , adaFigure
    , signedAdaFigure
    , signedUnits

      -- * Reading the view back
    , netBlock
    , netBlocks
    , flowStart
    , Figure (..)
    , readFigures
    , balances
    , readUtf8
    ) where

import Cardano.Crypto.Hash (hashFromBytes)
import Cardano.Ledger.Address
    ( Addr (..)
    , serialiseAccountAddress
    , serialiseAddr
    )
import Cardano.Ledger.Api.Tx (bodyTxL)
import Cardano.Ledger.Api.Tx.Body
    ( feeTxBodyL
    , mintTxBodyL
    , outputsTxBodyL
    , proposalProceduresTxBodyL
    , treasuryDonationTxBodyL
    )
import Cardano.Ledger.Api.Tx.Out (TxOut, addrTxOutL, mkBasicTxOut)
import Cardano.Ledger.BaseTypes (Network (Testnet))
import Cardano.Ledger.Coin (Coin (..))
import Cardano.Ledger.Conway (ConwayEra)
import Cardano.Ledger.Conway.Governance (ProposalProcedure)
import Cardano.Ledger.Core (TxCert)
import Cardano.Ledger.Credential (StakeReference (..))
import Cardano.Ledger.Hashes (ScriptHash (..))
import Cardano.Ledger.Mary.Value
    ( AssetName (..)
    , MaryValue (..)
    , MultiAsset (..)
    , PolicyID (..)
    )
import Cardano.Tx.RuleSet (RuleSetPackage)
import Cardano.Wallet.Tools.Ledger.Bundle (Bundle (..))
import Codec.Binary.Bech32 qualified as Bech32
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Data.Char (isDigit)
import Data.List (intercalate, isPrefixOf, stripPrefix)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.OSet.Strict qualified as OSet
import Data.Sequence.Strict qualified as StrictSeq
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word32, Word8)
import Lens.Micro ((&), (.~), (^.))
import Support.Ledger
    ( ConwayTx
    , fixedKey
    , hexOf
    , spendingBody
    , txOf
    )
import Support.Resolution (byronTxOut, outRef, produces)
import Support.SignView (bundleView, v2Bundle)
import Support.SignViewScripts
    ( accountOf
    , keyCredential
    , scriptCredential
    , withCertificates
    , withWithdrawals
    )

-- * Owners

-- | The enterprise address of a payment key of the seed, on a test network.
keyAt :: Word8 -> Addr
keyAt seed = Addr Testnet (keyCredential seed) StakeRefNull

{- | An address with the payment key of 'keyAt' and a stake key: a second
address of the same owner.
-}
stakedAt :: Word8 -> Word8 -> Addr
stakedAt seed stake =
    Addr Testnet (keyCredential seed) (StakeRefBase (keyCredential stake))

-- | The enterprise address of a payment script of the seed.
scriptAt :: Word8 -> Addr
scriptAt seed = Addr Testnet (scriptCredential seed) StakeRefNull

-- | The Byron address the resolution specs use.
byronAt :: Addr
byronAt = byronTxOut 1 ^. addrTxOutL

{- | An address as the view spells it, written here from the ledger's
serialisation: bech32 with the test prefix, or @byron:@ and hex.
-}
spelled :: Addr -> String
spelled address = case address of
    Addr{} -> bech32 "addr_test" (serialiseAddr address)
    AddrBootstrap{} -> "byron:" <> hexOf (serialiseAddr address)

-- | An owner no file names: its address and @(unnamed)@.
unnamed :: Addr -> String
unnamed address = spelled address <> " (unnamed)"

-- | The rewards of a stake key of the seed that no file names.
unnamedRewards :: Word8 -> String
unnamedRewards seed =
    "rewards of " <> stakeSpelled seed <> " (unnamed)"

-- | The stake address of the reward account of a key of the seed.
stakeSpelled :: Word8 -> String
stakeSpelled seed =
    bech32
        "stake_test"
        (serialiseAccountAddress (accountOf (keyCredential seed)))

bech32 :: T.Text -> ByteString -> String
bech32 prefix bytes =
    either (error . ("Support.SignViewFlow: " <>) . show) spelling $
        Bech32.humanReadablePartFromText prefix
  where
    -- an address with a stake part is longer than the strict form allows
    spelling hrp =
        T.unpack (Bech32.encodeLenient hrp (Bech32.dataPartFromBytes bytes))

-- * Tokens

-- | A token: the seed of its policy and the bytes of its name.
type Token = (Word8, ByteString)

token :: Word8 -> ByteString -> Token
token = (,)

policyBytes :: Word8 -> ByteString
policyBytes = BS.replicate 28

-- | The whole asset id, as the view spells it: policy, a point, name in hex.
tokenId :: Token -> String
tokenId (seed, name) = hexOf (policyBytes seed) <> "." <> hexOf name

multiAsset :: [(Token, Integer)] -> MultiAsset
multiAsset entries =
    MultiAsset
        ( Map.fromListWith
            (Map.unionWith (+))
            [ (policy seed, Map.singleton (AssetName (SBS.toShort name)) n)
            | ((seed, name), n) <- entries
            ]
        )
  where
    policy seed =
        PolicyID
            ( ScriptHash
                ( fromMaybe
                    (error "Support.SignViewFlow: not a policy")
                    (hashFromBytes (policyBytes seed))
                )
            )

-- | An output of the lovelace and the tokens to the address.
paying :: Addr -> Integer -> [(Token, Integer)] -> TxOut ConwayEra
paying address lovelace tokens =
    mkBasicTxOut address (MaryValue (Coin lovelace) (multiAsset tokens))

-- * A transaction and what it spends

-- | One transaction: what it spends, what it pays and what else it moves.
data World = World
    { spent :: [TxOut ConwayEra]
    -- ^ the outputs its inputs reference, each made by its own producer
    , paid :: [TxOut ConwayEra]
    , fee :: Integer
    , donation :: Integer
    , withdrawn :: [(Word8, Integer)]
    -- ^ reward accounts, by the seed of the stake key
    , certificates :: [TxCert ConwayEra]
    , proposals :: [ProposalProcedure ConwayEra]
    , minted :: [(Token, Integer)]
    }

emptyWorld :: World
emptyWorld = World [] [] 0 0 [] [] [] []

producers :: World -> [ConwayTx]
producers world =
    [produces n [out] | (n, out) <- zip [1 ..] (spent world)]

-- | The transaction of the world, spending the outputs of its producers.
worldTarget :: World -> ConwayTx
worldTarget world =
    txOf (spendingBody fixedKey refs 5000)
        & bodyTxL . outputsTxBodyL .~ StrictSeq.fromList (paid world)
        & bodyTxL . feeTxBodyL .~ Coin (fee world)
        & bodyTxL . treasuryDonationTxBodyL .~ Coin (donation world)
        & bodyTxL . mintTxBodyL .~ multiAsset (minted world)
        & bodyTxL . proposalProceduresTxBodyL
            .~ OSet.fromStrictSeq (StrictSeq.fromList (proposals world))
        & withCertificates (certificates world)
        & withWithdrawals
            [ (accountOf (keyCredential seed), amount)
            | (seed, amount) <- withdrawn world
            ]
  where
    refs = [outRef p 0 | p <- producers world]

-- | A version 2 bundle of the transaction and its producers, on a network.
worldBundle :: Word32 -> World -> Bundle
worldBundle magic' world =
    onMagic magic' (v2Bundle [worldTarget world] (producers world))

onMagic :: Word32 -> Bundle -> Bundle
onMagic magic' bundle = bundle{bundleNetworkMagic = magic'}

-- | The magic of mainnet.
mainnetNumber :: Word32
mainnetNumber = 764824073

-- | The view of the world under the rule set, on a network.
worldView :: Maybe RuleSetPackage -> Word32 -> World -> [String]
worldView rules magic' = bundleView rules . worldBundle magic'

-- * How the view spells figures

-- | A non-negative number with its thousands separated by commas.
grouped :: Integer -> String
grouped n = intercalate "," (reverse (map reverse (threes (reverse (show n)))))
  where
    threes [] = []
    threes s = take 3 s : threes (drop 3 s)

-- | ADA of a non-negative number of lovelace, to six decimals.
adaFigure :: Integer -> String
adaFigure lovelace =
    grouped whole <> "." <> replicate (6 - length digits) '0' <> digits
  where
    (whole, part) = lovelace `divMod` 1000000
    digits = show part

-- | The same with its sign.
signedAdaFigure :: Integer -> String
signedAdaFigure lovelace
    | lovelace < 0 = "-" <> adaFigure (negate lovelace)
    | otherwise = "+" <> adaFigure lovelace

-- | A signed raw quantity in units.
signedUnits :: Integer -> String
signedUnits n
    | n < 0 = "-" <> grouped (negate n) <> " units"
    | otherwise = "+" <> grouped n <> " units"

-- * Reading the view back

flowStart :: String
flowStart = "  net flow by owner:"

-- | The lines of the first transaction's net-flow block, its header included.
netBlock :: [String] -> [String]
netBlock ls = case netBlocks ls of
    [] -> []
    block : _ -> block

{- | The net-flow block of every transaction of a view, in order, each with
its header.
-}
netBlocks :: [String] -> [[String]]
netBlocks ls = case dropWhile (not . isPrefixOf flowStart) ls of
    [] -> []
    header : rest ->
        let (block, after) = span (isPrefixOf "    ") rest
        in  (header : block) : netBlocks after

-- | One rendered figure of a block.
data Figure
    = -- | a line in ADA, of an owner or of the ledger, with what follows
      -- the amount
      AdaLine String Integer
    | -- | a token line of the owner of the ADA line above it
      TokenLine String String Integer
    | -- | a minted or burned line
      MintLine String Integer
    | -- | a line that says the transaction does not add up
      DifferenceLine String
    deriving stock (Eq, Show)

{- | The figures of a block, line by line, in order. A line that carries an
amount and is not read here fails the property that reads it.
-}
readFigures :: [String] -> [Figure]
readFigures = go "" . drop 1
  where
    go _ [] = []
    go owner (l : ls)
        | Just rest <- stripPrefix "      token " l
        , (asset, after) <- break (== ' ') rest
        , asset' <- takeWhile (/= ':') asset
        , Just quantity <- quantityOf (afterColon (asset <> after)) =
            TokenLine owner asset' quantity : go owner ls
        | "      " `isPrefixOf` l = go owner ls
        | Just rest <- stripPrefix "    minted token " l = mint rest ls
        | Just rest <- stripPrefix "    burned token " l = mint rest ls
        | Just rest <- stripPrefix "    does not balance: " l =
            DifferenceLine rest : go owner ls
        | Just name <- stripPrefix "    no net change in ADA  " l =
            AdaLine name 0 : go name ls
        | Just rest <- stripPrefix "    " l
        , (figure, after) <- break (== ' ') rest
        , Just amount <- lovelaceOfFigure figure
        , Just name <- stripPrefix " ADA  " after =
            AdaLine name amount : go name ls
        | otherwise = go owner ls
      where
        mint rest more
            | (asset, after) <- break (== ' ') rest
            , Just quantity <- quantityOf (afterColon (asset <> after)) =
                MintLine (takeWhile (/= ':') asset) quantity : go owner more
            | otherwise = go owner more
    -- the text after the last colon that a space follows
    afterColon = pick ""
      where
        pick best s = case s of
            ':' : ' ' : rest -> pick rest rest
            _ : rest -> pick best rest
            [] -> best
    quantityOf s
        | "no net change" `isPrefixOf` s = Just 0
        | otherwise = integerOf (takeWhile (/= ' ') s)

integerOf :: String -> Maybe Integer
integerOf = \case
    '+' : digits -> number digits
    '-' : digits -> negate <$> number digits
    _ -> Nothing
  where
    number s =
        let d = filter (/= ',') s
        in  if not (null d) && all isDigit d then Just (read d) else Nothing

lovelaceOfFigure :: String -> Maybe Integer
lovelaceOfFigure s = case s of
    '+' : rest -> figure rest
    '-' : rest -> negate <$> figure rest
    _ -> Nothing
  where
    figure text = case break (== '.') text of
        (whole, '.' : part)
            | length part == 6
            , all isDigit part
            , w <- filter (/= ',') whole
            , not (null w)
            , all isDigit w ->
                Just (read w * 1000000 + read part)
        _ -> Nothing

{- | Whether the figures of a block, and nothing else, add up: the ADA of
its lines to minus the fee and the donation, and each token of the owners'
lines to what the body mints, which the mint and burn lines say too. A
difference the view admits, under either wording, is not adding up.
-}
balances
    :: Integer -> Integer -> [(String, Integer)] -> [Figure] -> Bool
balances fee' donation' mint' figures =
    null [() | DifferenceLine _ <- figures]
        && null
            [ name
            | AdaLine name _ <- figures
            , "deposits or refunds" `isPrefixOf` name
            ]
        && sum [n | AdaLine _ n <- figures] == negate (fee' + donation')
        && summed [(a, n) | TokenLine _ a n <- figures] == wanted
        && summed [(a, n) | MintLine a n <- figures] == wanted
  where
    wanted = summed mint'
    summed = Map.filter (/= 0) . Map.fromListWith (+)

-- | A file read as UTF-8 bytes, whatever the locale of the run.
readUtf8 :: FilePath -> IO String
readUtf8 path = T.unpack . TE.decodeUtf8 <$> BS.readFile path
