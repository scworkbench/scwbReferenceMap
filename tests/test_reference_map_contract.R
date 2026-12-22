# Check the public view with both optional families present and each absent.
.reference_map_check_fields <- function(x, calibration, transfer) {
  check <- function(op, run) {
    declared <- wb_op_interface(paste0("scwbreferencemap::reference_map_", op))$produces
    for (name in names(run$outputs)) {
      result <- run$outputs[[name]]
      if (result$kind != "obs_table") next
      columns <- declared[[name]]$columns
      types <- vapply(columns, `[[`, "", "type")
      if (name == "heldout_predictions") {
        # The fixture has k = 2, 3 and a single continuous key.
        expand <- function(patterns) unlist(lapply(c("2", "3"), function(k) {
          pair <- types[patterns]
          names(pair) <- sub("{key}", "trajectory", sub("{k}", k, names(pair), fixed = TRUE), fixed = TRUE)
          pair
        }))
        types <- c(types[1:3], if (!is.null(x$annotation)) expand(4:5),
                   if (!is.null(x$continuous)) expand(6:7))
      }
      actual <- vapply(result$table, typeof, "")
      stopifnot(identical(names(types), names(actual)),
                all(actual == types | (types == "numeric" & actual %in% c("double","integer"))))
    }
  }
  check("calibrate", calibration$run)
  check("transfer", transfer$run)
}

test_reference_map_end_to_end_contract <- function() {
  x <- reference_map_fixture(); on.exit(reference_map_close(x), add = TRUE)
  space_before <- wb_space(x$bundle, "reference")
  metadata_before <- wb_meta(x$bundle, cells = x$reference_cells,
    cols = c("cell_id", "donor"))
  calibration <- reference_map_calibrate(x)
  donor <- metadata_before$donor
  distances <- as.matrix(stats::dist(x$reference))
  expected_distance <- vapply(seq_along(donor), function(i)
    sort(distances[i, donor != donor[i]])[[2L]], numeric(1))
  expected_threshold <- stats::quantile(expected_distance, c(.8, .95),
    names = FALSE, type = 7)
  stopifnot(isTRUE(all.equal(
      calibration$run$outputs$heldout_predictions$table$distance_statistic,
      expected_distance, tolerance = 1e-12)),
    isTRUE(all.equal(calibration$run$outputs$thresholds$table$threshold,
      expected_threshold, tolerance = 1e-12)),
    setequal(names(calibration$run$outputs), c("calibration",
    "calibration_metrics", "coverage_limitations", "heldout_predictions",
    "thresholds")),
    identical(calibration$run$outputs$heldout_predictions$table$cell_id,
      x$reference_cells),
    identical(calibration$run$outputs$coverage_limitations$table$
      holdout_category, c("donor_a", "donor_b", "donor_c")),
    identical(calibration$run$params$holdout_group_field, "donor"),
    identical(calibration$run$params$primary_k, 3L),
    identical(wb_space(x$bundle, "reference"), space_before),
    identical(wb_meta(x$bundle, cells = x$reference_cells,
      cols = c("cell_id", "donor")), metadata_before))
  retained <- reference_map_promote_calibration(x, calibration)
  transfer <- reference_map_transfer(x, retained$model_id)
  .reference_map_check_fields(x, calibration, transfer)
  summary <- transfer$run$outputs$per_query_summary$table
  expected <- reference_map_ledger(x)$table
  expected_distance <- as.numeric(tapply(expected$distance,
    factor(expected$query_cell_id, levels = x$query_cells), stats::median))
  stopifnot(!any(x$query_cells %in% x$reference_cells),
    isTRUE(all.equal(summary$distance_statistic, expected_distance,
      tolerance = 1e-12)),
    identical(summary$query_cell_id, x$query_cells),
    identical(summary$support_call,
      c("supported", "borderline", "out_of_reference")),
    identical(transfer$run$outputs$support_call$cell_id, x$query_cells),
    identical(transfer$run$outputs$support_call$value,
      c("supported", "borderline", "out_of_reference")),
    identical(transfer$run$outputs$accepted_annotation$table$query_cell_id,
      x$query_cells[1:2]),
    identical(unique(transfer$run$outputs$accepted_annotation$table$output_key),
      "mapped_state"),
    !"q_out" %in% transfer$run$outputs$accepted_annotation$table$query_cell_id,
    all(c("diagnostic.distance_statistic", "mapped_trajectory") %in%
      transfer$run$outputs$numeric_outputs$key),
    !any(transfer$run$outputs$numeric_outputs$key == "mapped_trajectory" &
      transfer$run$outputs$numeric_outputs$cell_id == "q_out"),
    any(transfer$run$outputs$continuous_estimates$table$query_cell_id ==
      "q_out"),
    identical(transfer$run$outputs$continuous_acceptance$table$
      acceptance_reason,
      c("accepted", "accepted", "out_of_reference")),
    identical(transfer$run$params$supported_threshold, .2),
    identical(transfer$run$params$out_of_reference_threshold, 20),
    identical(transfer$run$params$continuous_acceptance$mode,
      "support_only"))
  numeric <- transfer$run$outputs$numeric_outputs
  zero <- numeric$key == "diagnostic.normalized_entropy" & numeric$value == 0
  stopifnot(any(zero), all(1 / numeric$value[zero] == Inf))
  promoted <- wb_session_promote_current(x$bundle, transfer$session,
    outputs = names(transfer$run$outputs), created_by = "synthetic-contract")
  transfer_rows <- promoted$promoted[
    promoted$promoted$run_id == transfer$run$run_id, ]
  stopifnot(setequal(transfer_rows$output, names(transfer$run$outputs)),
    all(transfer_rows$status == "ok"))
  TRUE
}

test_reference_map_continuous_acceptance_contract <- function() {
  x <- reference_map_fixture()
  on.exit(reference_map_close(x), add = TRUE)
  calibration <- reference_map_calibrate(x)
  retained <- reference_map_promote_calibration(x, calibration)
  policy <- list(mode = "support_and_annotation",
    accepted_annotation_values = "state_1",
    minimum_annotation_confidence = .5)
  transfer <- reference_map_transfer(x, retained$model_id,
    continuous_acceptance = policy)
  acceptance <- transfer$run$outputs$continuous_acceptance$table
  stopifnot(identical(acceptance$query_cell_id, x$query_cells),
    identical(acceptance$acceptance_reason,
      c("accepted", "annotation_not_accepted", "out_of_reference")),
    identical(acceptance$accepted, c(TRUE, FALSE, FALSE)),
    all(is.finite(acceptance$raw_estimate)),
    identical(transfer$run$outputs$numeric_outputs$cell_id[
      transfer$run$outputs$numeric_outputs$key == "mapped_trajectory"],
      "q_supported"),
    all(x$query_cells %in%
      transfer$run$outputs$continuous_estimates$table$query_cell_id))

  labels <- rep("out_domain", length(x$reference_cells))
  labels[c(1L, 5L)] <- "in_domain"
  y <- reference_map_fixture(annotation_values = labels)
  on.exit(reference_map_close(y), add = TRUE)
  calibration_y <- reference_map_calibrate(y)
  retained_y <- reference_map_promote_calibration(y, calibration_y)
  low <- reference_map_transfer(y, retained_y$model_id,
    continuous_acceptance = list(mode = "support_and_annotation",
      accepted_annotation_values = "in_domain",
      minimum_annotation_confidence = .9))
  low_acceptance <- low$run$outputs$continuous_acceptance$table
  stopifnot(identical(low_acceptance$acceptance_reason[[1L]],
      "annotation_confidence_too_low"),
    !low_acceptance$accepted[[1L]], is.finite(low_acceptance$raw_estimate[[1L]]))

  z <- reference_map_fixture(continuous_values = rep(NA_real_, 12L))
  on.exit(reference_map_close(z), add = TRUE)
  calibration_z <- suppressWarnings(reference_map_calibrate(z))
  retained_z <- reference_map_promote_calibration(z, calibration_z)
  unavailable <- reference_map_transfer(z, retained_z$model_id)
  unavailable_acceptance <-
    unavailable$run$outputs$continuous_acceptance$table
  stopifnot(identical(unavailable_acceptance$acceptance_reason,
      c("continuous_value_unavailable", "continuous_value_unavailable",
        "out_of_reference")),
    all(is.na(unavailable_acceptance$raw_estimate)))

  wb_session_discard(transfer$session)
  invalid <- try(reference_map_transfer(x, retained$model_id,
    continuous_acceptance = list(mode = "support_and_annotation",
      accepted_annotation_values = "unknown", minimum_annotation_confidence = .5)),
    silent = TRUE)
  incomplete_labels <- paste0("state_", rep(seq_len(4L), times = 3L))
  incomplete_labels[c(5L, 9L)] <- NA_character_
  incomplete <- reference_map_fixture(annotation_values = incomplete_labels)
  on.exit(reference_map_close(incomplete), add = TRUE)
  incomplete_calibration <- reference_map_calibrate(incomplete)
  incomplete_retained <- reference_map_promote_calibration(incomplete,
    incomplete_calibration)
  incomplete_transfer <- try(reference_map_transfer(incomplete,
    incomplete_retained$model_id,
    continuous_acceptance = list(mode = "support_and_annotation",
      accepted_annotation_values = "state_1",
      minimum_annotation_confidence = .5)), silent = TRUE)
  stopifnot(inherits(invalid, "try-error"),
    inherits(incomplete_transfer, "try-error"),
    grepl("requires complete reference annotations",
      as.character(incomplete_transfer), fixed = TRUE))
  TRUE
}

test_reference_map_optional_modes_and_negatives_contract <- function() {
  for (mode in c("annotation", "continuous")) {
    x <- reference_map_fixture(annotation = mode == "annotation",
      continuous = mode == "continuous")
    calibration <- reference_map_calibrate(x)
    stopifnot(nrow(calibration$run$outputs$heldout_predictions$table) == 12L)
    retained <- reference_map_promote_calibration(x, calibration)
    transfer <- reference_map_transfer(x, retained$model_id)
    .reference_map_check_fields(x, calibration, transfer)
    if (mode == "annotation") stopifnot(
      nrow(transfer$run$outputs$accepted_annotation$table) == 2L,
      all(is.na(transfer$run$outputs$continuous_estimates$table$reference_key)))
    if (mode == "continuous") stopifnot(
      nrow(transfer$run$outputs$accepted_annotation$table) == 0L,
      "mapped_trajectory" %in% transfer$run$outputs$numeric_outputs$key)
    reference_map_close(x)
  }
  x <- reference_map_fixture(); on.exit(reference_map_close(x), add = TRUE)
  calibration <- reference_map_calibrate(x)
  retained <- reference_map_promote_calibration(x, calibration)
  bad <- reference_map_ledger(x)
  bad$table$distance[[1L]] <- bad$table$distance[[1L]] + 1
  rejected <- try(reference_map_transfer(x, retained$model_id, bad),
    silent = TRUE)
  reversed <- try(reference_map_transfer(x, retained$model_id,
    supported_threshold = 5, out_of_reference_threshold = 2), silent = TRUE)
  wb_add_space(x$bundle, "reference_alias", x$reference)
  mismatched <- try(reference_map_transfer(x, retained$model_id,
    reference_space = "reference_alias"), silent = TRUE)
  stopifnot(inherits(rejected, "try-error"),
    grepl("Neighbor distances do not authenticate", as.character(rejected),
      fixed = TRUE),
    inherits(reversed, "try-error"),
    inherits(mismatched, "try-error"),
    grepl("Calibration was fitted to a different reference space",
      as.character(mismatched), fixed = TRUE))
  TRUE
}

test_reference_map_coverage_leakage_and_stability_contract <- function() {
  labels <- paste0("state_", rep(seq_len(4L), times = 3L))
  labels[[1L]] <- "rare_state"
  x <- reference_map_fixture(annotation_values = labels)
  on.exit(reference_map_close(x), add = TRUE)
  calibration <- reference_map_calibrate(x)
  coverage <- calibration$run$outputs$coverage_limitations$table
  stopifnot(identical(coverage$holdout_category,
      c("donor_a", "donor_b", "donor_c")),
    grepl("rare_state", coverage$absent_annotation_categories[[1L]],
      fixed = TRUE),
    identical(calibration$run$outputs$heldout_predictions$table$cell_id,
      x$reference_cells))
  retained <- reference_map_promote_calibration(x, calibration)
  transfer <- reference_map_transfer(x, retained$model_id)
  categorical <- transfer$run$outputs$categorical_estimates$table
  continuous <- transfer$run$outputs$continuous_estimates$table
  stopifnot(identical(unique(categorical$k), c(2L, 3L)),
    all(is.finite(categorical$confidence)),
    all(categorical$normalized_entropy >= 0 &
      categorical$normalized_entropy <= 1),
    all(is.finite(continuous$cross_k_sensitivity)),
    any(continuous$n_non_missing < continuous$k))

  shifted <- x$query
  shifted[,] <- shifted + 1000
  y <- reference_map_fixture(annotation_values = labels,
    query_values = shifted)
  on.exit(reference_map_close(y), add = TRUE)
  other <- reference_map_calibrate(y)
  stopifnot(identical(calibration$run$outputs$thresholds$table,
      other$run$outputs$thresholds$table),
    identical(calibration$run$outputs$calibration_metrics$table,
      other$run$outputs$calibration_metrics$table),
    identical(calibration$run$outputs$coverage_limitations$table,
      other$run$outputs$coverage_limitations$table))
  TRUE
}

test_reference_map_replay_promotion_reopen_contract <- function() {
  x <- reference_map_fixture()
  root <- x$root
  on.exit({
    try(wb_close_bundle(x$bundle), silent = TRUE)
    unlink(root, recursive = TRUE, force = TRUE)
  }, add = TRUE)
  calibration <- reference_map_calibrate(x)
  retained <- reference_map_promote_calibration(x, calibration)
  neighbors <- reference_map_neighbors(x)
  ledger_promotion <- wb_session_promote_current(x$bundle, neighbors$session,
    outputs = names(neighbors$run$outputs), created_by = "synthetic-ledger")
  stopifnot(all(ledger_promotion$promoted$status == "ok"))
  neighbor_id <- ledger_promotion$promoted$artifact_id[
    ledger_promotion$promoted$output == "neighbors"]
  ledger <- wb_ref_artifact(neighbor_id, "neighbors")
  first <- reference_map_transfer(x, retained$model_id, ledger)
  wb_session_discard(first$session)
  second <- reference_map_transfer(x, retained$model_id, ledger)
  stopifnot(identical(first$run$outputs, second$run$outputs),
    identical(first$run$outputs$per_query_summary$table$query_cell_id,
      x$query_cells))

  manifest <- jsonlite::read_json(system.file("scworkbench",
    "operation-pack.json", package = "scwbReferenceMap"),
    simplifyVector = FALSE)
  operation <- Filter(function(value) identical(value$name,
    "reference_map_transfer"), manifest$operations)[[1L]]
  stopifnot(all(vapply(operation$promotion_closure, function(value)
    setequal(unlist(value, use.names = FALSE), names(first$run$outputs)),
    logical(1))))
  promoted <- wb_session_promote_current(x$bundle, second$session,
    outputs = names(first$run$outputs), created_by = "synthetic-closure")
  stopifnot(all(promoted$promoted$status == "ok"),
    setequal(promoted$promoted$output, names(first$run$outputs)),
    isTRUE(wb_finalize_recipient_bundle(x$bundle)$ready))
  artifact_ids <- promoted$promoted$artifact_id
  wb_close_bundle(x$bundle)
  x$bundle <- wb_open_bundle(root, read_only = TRUE)
  reopened <- lapply(artifact_ids, function(id) wb_art_load(x$bundle, id))
  stopifnot(length(reopened) == length(first$run$outputs),
    all(vapply(reopened, function(value) inherits(value, "wb_primitive"),
      logical(1))))

  restored <- reopened[[which(promoted$promoted$output == "numeric_outputs")]]
  original <- first$run$outputs$numeric_outputs
  fields <- c("key", "cell_id", "value", "value_type", "meta")
  stopifnot(identical(restored[fields], original[fields], num.eq = FALSE))
  summary_id <- promoted$promoted$artifact_id[
    promoted$promoted$output == "per_query_summary"]
  lineage <- wb_prov_artifact_lineage(x$bundle, summary_id, direction = "upstream")
  stopifnot(all(paste0("artifact:", c(retained$model_id, neighbor_id)) %in%
      lineage$nodes$id))
  TRUE
}

test_reference_map_calibration_vector_contracts <- function() {
  reference_map_activate_pack()
  slots <- wb_op_interface("scwbreferencemap::reference_map_calibrate")$inputs
  for (name in c("reference_annotation", "reference_continuous")) {
    slot <- slots[[name]]
    expected <- if (name == "reference_annotation") "categorical" else "continuous"
    stopifnot(isFALSE(slot$required), identical(slot$vector_contract$role, "any"),
      identical(unlist(slot$vector_contract$value_kinds, use.names = FALSE), expected))
  }
  x <- reference_map_fixture()
  on.exit(reference_map_close(x))
  x$annotation <- wb_prim_cell_vector(
    stats::setNames(as.double(seq_along(x$reference_cells)), x$reference_cells),
    value_type = "continuous")
  failure <- tryCatch(reference_map_calibrate(x), error = identity)
  stopifnot(inherits(failure, "error"),
    grepl("reference_annotation requires categorical", conditionMessage(failure), fixed = TRUE))
  TRUE
}
