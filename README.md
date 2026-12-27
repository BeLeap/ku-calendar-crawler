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
than write a partial calendar.

The scheduled GitHub Actions run uses the default list in
`.github/workflows/run.yaml`. A manual run accepts a space-separated
`targets` input in the same format. The selected semesters replace the
published calendar, so include all semesters you want to retain.

Run the target-selection tests with `cabal test targets-test`.
