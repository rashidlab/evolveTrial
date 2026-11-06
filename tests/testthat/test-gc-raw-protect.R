# Regression test for the unprotected raw-vector lists in the C++ chunk return path (src/simulate_chunk.cpp and
# src/simulate_chunk_exact.cpp, final_n_raw / final_events_raw / final_time_raw). Those results were held as bare SEXP
# after the protecting Rcpp::List was destroyed and the next allocation could collect them, which returned corrupted
# raw lists or crashed R (multistart evaluation, ENGINE_ASAN.md, 2026-11-06). Under gctorture(TRUE) a full GC runs at
# every allocation, so an unprotected SEXP is collected deterministically. Method of the diagnosis scripts gc_cpp_one.R
# and gc_window_test.R: call once normally and once under gctorture from the same RNG state, serialize() the torture
# result as a FORK worker does, and require identical() lists. Small (40 trials, scenarios 1 and 2 of two captures,
# about 15 s) but slow for CRAN, so skipped there; uses the step 2a captures and skips without them. On the unpatched
# 764208e build these frames return a corrupted final_n_raw or crash R (signal 11); 10 trials did not always trigger it.

ns <- function(name) getFromNamespace(name, "evolveTrial")
cap_path <- function(D) testthat::test_path("..", "..", "dev", "perf", "evidence", "args", paste0("args_", D, ".rds"))

gc_frame <- function(d, scenario, R) {
  rsp <- ns("run_simulation_pure")
  args_i <- utils::modifyList(d$base_args, d$scens[[scenario]], keep.null = TRUE)
  args_i$return_percentiles <- FALSE
  args_i$percentile_probs <- c(0, 0.25, 0.5, 0.75, 0.9, 1.0)
  args_i$return_variance <- TRUE
  args_i <- args_i[intersect(names(args_i), names(formals(rsp)))]
  args_i$num_simulations <- as.integer(R)
  old <- options(evolveTrial.chunk_probe = function(env) env, evolveTrial.looks_stop_at_final = TRUE)
  on.exit(options(old), add = TRUE)
  env <- do.call(rsp, args_i)
  stopifnot(is.environment(env))
  env
}

raw_names <- c("final_n_raw", "final_events_raw", "final_time_raw")

expect_raw_intact <- function(r0, r1, A) {
  for (nm in raw_names) expect_false(is.null(r0[[nm]]), info = nm)
  expect_true(is.list(r0$final_n_raw) && length(r0$final_n_raw) == A)
  expect_true(is.list(r0$final_events_raw) && length(r0$final_events_raw) == A)
  expect_true(all(vapply(r0$final_n_raw, is.double, logical(1))))
  expect_true(is.double(r0$final_time_raw))
  for (nm in raw_names) expect_identical(r1[[nm]], r0[[nm]], info = nm)
  expect_identical(r1, r0)
}

test_that("raw lists of the C++ chunk and the exact reduce survive gctorture (collect_raw_n and return_variance TRUE)", {
  skip_on_cran()
  for (D in c("R01", "R23")) {
    skip_if_not(file.exists(cap_path(D)), paste("capture", D, "not available"))
    d <- readRDS(cap_path(D))
    for (sc in 1:2) {
      env <- gc_frame(d, sc, 40)
      cfg <- env$cfg
      expect_true(isTRUE(cfg$collect_raw_n))
      expect_true(isTRUE(cfg$return_variance))
      A <- length(cfg$arm_names)
      si <- seq_len(40)
      # phase 1 engine (.simulate_chunk_cpp), same RNG state for both calls
      f_cpp <- ns(".simulate_chunk_cpp")
      set.seed(20261106); rng <- .Random.seed
      r0 <- f_cpp(si, cfg)
      assign(".Random.seed", rng, envir = globalenv())
      gctorture(TRUE); r1 <- tryCatch(f_cpp(si, cfg), finally = gctorture(FALSE))
      r1 <- unserialize(serialize(r1, NULL))
      expect_raw_intact(r0, r1, A)
      # exact engine: one block, reduced normally and under gctorture
      blk <- ns(".simulate_chunk_exact")(si, cfg, c(1L, 2L))
      f_red <- ns(".exact_reduce")
      e0 <- f_red(list(blk), cfg, length(si))
      gctorture(TRUE); e1 <- tryCatch(f_red(list(blk), cfg, length(si)), finally = gctorture(FALSE))
      e1 <- unserialize(serialize(e1, NULL))
      expect_raw_intact(e0, e1, A)
    }
  }
})
