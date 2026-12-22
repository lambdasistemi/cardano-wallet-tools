# Data — 81

- Owner: a payment credential, a Byron address, or a reward account's
  credential. Two addresses with one payment credential are one owner; a
  payment and a reward credential of the same bytes are two.
- Owner flow: owner, its distinct addresses in order, value spent, value
  received. Net is received minus spent, never stored beside them.
- Net flow: owner flows in order, stated deposits, stated refunds, mint, fee,
  donation, whether a certificate can hide a deposit, and the ADA and token
  differences left over. A flow exists only when every spending input is
  resolved.
- Invariant: owners + stated deposits - stated refunds + difference
  = -(fee + donation) in ADA; owners + difference = mint for each token.
