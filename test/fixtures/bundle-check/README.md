# Output of `bundle check` without `--local-overlay`

Each `*.golden` file is the standard output (`out:`), the standard error
(`err:`) and the exit status of `cwt bundle check` as it was on the commit
before the option `--local-overlay` was added (16f43a0), run from the root of
the repository on the fixtures named in the file `cases`. The unit suite runs
the same commands and requires the same lines and status.
