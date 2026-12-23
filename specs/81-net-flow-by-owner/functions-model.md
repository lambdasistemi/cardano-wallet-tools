# Functions — 81 (new, exported)

- `adaText :: Coin -> Text`; `signedAdaText :: Integer -> Text`;
  `groupedText :: Integer -> Text`
- `networkName :: Word32 -> Text`
- `slotTime :: Word32 -> SlotNo -> Maybe UTCTime` — nothing off the three
  public networks
- `netFlow :: Map TxIn (TxOut ConwayEra) -> TxBody TopTx ConwayEra -> Maybe NetFlow`
  — nothing when a spending input is unresolved
- `netFlowLines` and `validityLines` in `SignView`, taking the overlay names
  and the magic as arguments
