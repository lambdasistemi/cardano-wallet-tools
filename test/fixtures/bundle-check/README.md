# Output of `bundle check` without `--local-overlay`

For each line of `cases`, `NAME.out` and `NAME.err` are the bytes written to
standard output and standard error, and `NAME.status` the exit status, of
`cwt bundle check` as it was on the commit before the option
`--local-overlay` was added (16f43a0), run from the root of the repository
with the arguments of the line. The unit suite runs the same arguments and
requires the same bytes, final newline included, and the same status.

Since #100 the standard error of these runs also says which rules were
applied: `no rules applied` when no rule set package was given, and
`, identity not pinned` after the identity on the `rule set:` line when
the package was not pinned. The standard output and the statuses are as
they were.

Since #88 the standard error also says which context layer was in use, on
the line after the rule set: `context: none in use` when there is none.
