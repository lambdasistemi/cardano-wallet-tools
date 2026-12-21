# Functions model (#61)

No Haskell functions change. New or changed Nix/CI entry points:

- `apps.x86_64-linux.devnet-acceptance` — unchanged name and invocation, no
  arguments.
- consumer lock check — one command invoked by the new hosted CI job; inputs:
  the repository revision under test and the control revision; exit 0 only
  when the branch consumer is clean and the control finds the defect.
