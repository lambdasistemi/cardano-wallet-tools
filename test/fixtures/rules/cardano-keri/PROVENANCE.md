# Provenance of the cardano-keri package

`other-steps/` is `rules-packages/other-steps` of lambdasistemi/cardano-keri
at commit `02dd5083d64b8cd843b024648d904ceeef6087d6`, unchanged
(`git archive 02dd5083 rules-packages/other-steps`).

It is a rule set package that names no payer: the payer is the signer's own
overlay, `other-steps/examples/payer.local-overlay.ttl`. The unit suite makes
a bundle of its honest `nothing-but-payments` example and of its
`stranger-output` example, with `examples/producer.hex` as the producer, and
checks them with and without that overlay (`bundle check --local-overlay`).
