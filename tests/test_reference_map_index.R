test_reference_map_index <- function() {
  index <- getFromNamespace(".refmap_query_index", "scwbReferenceMap")
  cells <- c("z", "a", "10", "2")
  ledger <- data.frame(query_cell_id = c(cells, rev(cells), cells[1:2]))
  rows <- index(ledger, cells)
  for (i in seq_along(cells))
    stopifnot(identical(rows[[i]], which(ledger$query_cell_id == cells[i])))
  for (bad in list(cells[-1], c(cells,"absent")))
    stopifnot(inherits(try(index(ledger, bad), silent = TRUE), "try-error"))
  TRUE
}

test_reference_map_near_ties <- function() {
  knn <- getFromNamespace(".refmap_exact_knn", "scwbReferenceMap")
  for (d in c(20L, 256L)) {
    x <- matrix(8e-9, 4L, d, dimnames = list(letters[1:4], NULL))
    x[,1L] <- 1
    x[1L,] <- c(1 + .Machine$double.eps, rep(0, d - 1L))
    x[2L,2L] <- 0
    x[3L,3L] <- 8.8e-9
    q <- matrix(0, 3L, d, dimnames = list(c("z","a","q"), NULL))
    dist <- sqrt(rowSums(x^2))
    for (k in 1:4) {
      selected <- order(dist, seq_along(dist))[seq_len(k)]
      expected <- data.frame(query_cell_id = rep(rownames(q), each = k),
        neighbor_rank = rep(seq_len(k), 3L), cell_id = rep(rownames(x)[selected], 3L),
        distance = rep(unname(dist[selected]), 3L), stringsAsFactors = FALSE)
      stopifnot(identical(knn(q, x, k, 2L), expected))
    }
  }
  TRUE
}
