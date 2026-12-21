# Output of `bundle check` without `--local-overlay`

For each line of `cases`, `NAME.out` and `NAME.err` are the bytes written to
standard output and standard error, and `NAME.status` the exit status, of
`cwt bundle check` as it was on the commit before the option
`--local-overlay` was added (16f43a0), run from the root of the repository
with the arguments of the line. The unit suite runs the same arguments and
requires the same bytes, final newline included, and the same status.
