# scwbReferenceMap

`scwbReferenceMap` is the official, dataset-agnostic scWorkbench operation
pack for calibrating a frozen reference and mapping other cells into it.
Installation is inert; activate the pack through the explicit scWorkbench
operation-pack boundary.

## Operations

- `scwbreferencemap::reference_map_calibrate` performs leave-one-category-out
  calibration using a configurable categorical metadata field (default
  `orig.ident`). It accepts an optional categorical annotation and optional
  named continuous vectors. A single supplied continuous vector is selected as
  primary automatically; for a family, set `primary_continuous_key` to the
  chosen trajectory/pseudotime or other continuous axis.
- `scwbreferencemap::reference_map_transfer` authenticates an externally
  produced query-to-reference neighbor ledger against the frozen reference,
  applies calibrated or caller-overridden distance thresholds, and emits
  `supported`, `borderline`, or `out_of_reference` calls. It retains raw
  categorical and continuous estimates but withholds accepted transferred
  values for out-of-reference queries.

Transfer optionally accepts a continuous-value policy. The default
`list(mode = "support_only")` preserves support-only behavior: both supported
and borderline queries may publish continuous values. A domain-aware policy
can additionally require the primary-k annotation prediction to belong to an
accepted set with a declared minimum confidence:

```r
continuous_acceptance = list(
  mode = "support_and_annotation",
  accepted_annotation_values = c("in_domain"),
  minimum_annotation_confidence = 0.5
)
```

Domain-aware acceptance requires a non-missing annotation for every reference
cell so that unlabeled neighbors cannot inflate annotation confidence.

Raw estimates remain in `continuous_estimates`. The
`continuous_acceptance` table records one decision per query and continuous
key with one of `accepted`, `out_of_reference`, `annotation_not_accepted`,
`annotation_confidence_too_low`, or `continuous_value_unavailable`.

The provisional defaults are `k = 15, 30, 50`, primary `k = 30`, median
first-30 neighbor distance, and q95/q99 support thresholds. Transfer may
override the two numeric thresholds without changing the retained calibration.
Categorical transfer reports confidence, top-two margin, normalized entropy,
and cross-k agreement. Continuous transfer uses
`exp(-(distance / kth_distance)^2)` weights and reports weighted median, q25,
q75, IQR, and cross-k sensitivity while preserving missing reference values.
Accepted continuous values are published as a sparse typed vector family under
caller-supplied keys. Accepted categorical values are published as a typed
table with `query_cell_id`, caller-supplied `output_key`, and `value`; withheld
out-of-reference cells are absent rather than assigned a synthetic label.

## Reference identity and leakage protection

Calibration consumes the authenticated reference space plus a reference matrix
used only to authorize the selected metadata field. Query information is not a
calibration input. The retained calibration model is linked to the exact
reference-space identity and contains the calibrated annotation/continuous
values. Transfer reauthenticates the model linkage, reference axis, query and
reference coordinates, neighbor ranks, candidate tie order, and every ledger
distance before producing outputs.

The pack never modifies source bundles directly. Publication remains a
scWorkbench promotion step and all outputs from each operation form one atomic
promotion closure.

## Core support

Use scWorkbench 0.1.14 or later in the 0.1 series and activate the installed
pack with `wb_operation_pack_load("scwbReferenceMap")`. The current SDK gives
the reference space, neighbor ledger and calibration reference participation
while the query space supplies the selected axis. See
[CORE_LIMITATION.md](CORE_LIMITATION.md) for the mapping from the older ABI.

A ledger can come from `scwbrepresentation::knn_neighbors`. Run it on a union
in the same coordinate frame, supplying query and candidate cell IDs in the
order of their respective spaces. Request at least the largest calibrated k
and use disjoint query and reference IDs. Each query excludes itself by default. Use `wb_ref_run(run_id, "neighbors")` in the
same session or `wb_ref_artifact(artifact_id, "neighbors")` after promotion.
Refer to the promoted calibration with
`wb_ref_artifact(calibration_id, "calibration")`.

## Executable operation examples

* [mapping.R](inst/examples/mapping.R) — Hold out donors, calibrate support and inspect query-level transfer decisions. Also requires scwbRepresentation.

Each script creates a temporary bundle. The small datasets and computation
budgets demonstrate the interfaces. Choose settings appropriate to the
scientific question before analyzing real data.

After installing the pack and its dependencies, run an example from the
repository root in a fresh process.

```sh
Rscript --vanilla inst/examples/mapping.R
```

The [operation index](inst/scworkbench/examples.tsv) links every operation
to its installed example. With this pack active, use
`wb$guide("scwbreferencemap::reference_map_calibrate")` in scwbClient to see the call template,
argument guidance and installed script path.
