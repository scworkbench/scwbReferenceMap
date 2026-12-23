# scwbReferenceMap 0.2.1

- Index neighbours once for calibration and transfer. Keep within-query order.
- Use preallocated columns and exhaustive distance comparisons for uncertain
  calibration cutoffs, including floating-point near ties.

# scwbReferenceMap 0.2.0

- Added an optional continuous-acceptance policy that can require both
  reference support and confident membership in selected reference annotation
  values before publishing accepted continuous outputs.
- Added per-query, per-continuous-key acceptance decisions and reasons while
  retaining raw continuous estimates for every query.
- Preserved the previous support-only acceptance behavior as the default,
  including acceptance of both supported and borderline queries.
- Gated transfer now rejects calibrations with incomplete reference annotations
  so missing neighbor labels cannot inflate annotation confidence.
- Ported declarations and readers to the current SDK in scWorkbench 0.1.14.
  Transfer uses SDK reference participation for independent reference axes and
  verifies the supplied reference space against the retained calibration link.

# scwbReferenceMap 0.1.0

- Added generic leave-one-category-out reference-map calibration with
  configurable holdout metadata, k values, primary k, support quantiles,
  optional categorical annotations, and optional continuous vector families.
- Added reusable retained calibration artifacts tied to authenticated
  reference-space identities.
- Added authenticated query-to-reference transfer with supported, borderline,
  and out-of-reference calls; caller threshold overrides; categorical
  confidence diagnostics; weighted continuous summaries; raw audit estimates;
  and out-of-reference withholding.
- Added exact synthetic qualification for non-default holdout fields, category
  coverage gaps, annotation-only and continuous-only transfer, leakage
  prevention, cross-k diagnostics, identity mismatches, deterministic replay,
  promotion closure, finalized read-only reopen, and missing dependencies.
- Uses the approved ABI-v3 reference-only effective-cell declaration for the
  authenticated neighbor ledger and self-linked calibration artifact.
