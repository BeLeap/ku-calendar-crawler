# KU Calendar Crawler

Generate one `result.ics` for one or more academic semesters.

```sh
nix run -- 2026 1 2026 2
# Or with Cabal:
cabal run example -- 2026 1 2026 2
```

Pass one or more `YEAR TERM` pairs; terms are `1` or `2`. The
crawler resolves each semester's category ID from the registrar's semester
selector. Invalid or unavailable semesters cause the command to fail rather
than write a partial calendar. Use `--if-available YEAR TERM` to explicitly
allow an upcoming semester to be skipped until it appears in the selector;
the crawler prints a warning when skipped. A missing required semester or
an empty result still fails.

Dates include the registrar's final day, explicit month prefixes are
respected, and different events sharing a title are kept by UID.

The scheduled GitHub Actions run uses the default list (2025 and 2026, plus 2027-1 when available) in
`.github/workflows/run.yaml`. A manual run accepts a space-separated
`targets` input in the same format. The selected semesters replace the
published calendar, so include all semesters you want to retain.

Run the target-selection and calendar regression tests with `cabal test`.
