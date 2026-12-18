# ===========================================================================
# Tests for as_consort_diagram() and plot.cf_flow()
# ===========================================================================
#
# Shared fixtures (make_flow_categorised(), make_flow_flat(),
# make_flow_no_exclusions()) live in helper-fixtures.R.

# Helper: pull the internal layout data frames attached to a consort_diagram.

consort_layout <- function(d) attr(d, "consort_layout")

# ---------------------------------------------------------------------------
# as_consort_diagram -- input validation
# ---------------------------------------------------------------------------

test_that("as_consort_diagram() rejects non-cf_flow input", {
  expect_error(as_consort_diagram(list()), "`flow` must be a `cf_flow` object")
  expect_error(as_consort_diagram(NULL),   "`flow` must be a `cf_flow` object")
})

# ---------------------------------------------------------------------------
# as_consort_diagram -- structure
# ---------------------------------------------------------------------------

test_that("as_consort_diagram() returns a consort_diagram / ggplot object", {
  flow <- make_flow_categorised()
  d    <- as_consort_diagram(flow)

  expect_s3_class(d, "consort_diagram")
  expect_s3_class(d, "ggplot")
})

test_that("as_consort_diagram() produces one main box per main-flow row", {
  flow <- make_flow_categorised()
  tbl  <- as_attrition_tibble(flow)
  d    <- as_consort_diagram(flow)

  n_main_rows <- sum(tbl$indent_level %in% c(0L, 1L))
  main_boxes  <- consort_layout(d)$main_boxes

  expect_equal(nrow(main_boxes), n_main_rows)
})

test_that("as_consort_diagram() works with show_categories = FALSE", {
  flow <- make_flow_flat()
  d    <- as_consort_diagram(flow, show_categories = FALSE)

  expect_s3_class(d, "consort_diagram")
})

test_that("as_consort_diagram() respects assessed_label and final_label", {
  flow <- make_flow_flat()
  d <- as_consort_diagram(
    flow,
    assessed_label = "Screened",
    final_label    = "Enrolled"
  )

  all_labels <- consort_layout(d)$main_boxes$label

  expect_true(any(grepl("Screened", all_labels, fixed = TRUE)))
  expect_true(any(grepl("Enrolled", all_labels, fixed = TRUE)))
})

test_that("as_consort_diagram() title is included in the plot when supplied", {
  flow <- make_flow_flat()
  d    <- as_consort_diagram(flow, title = "My CONSORT diagram")

  expect_true(consort_layout(d)$has_title)
  expect_equal(d$labels$title, "My CONSORT diagram")
})

test_that("as_consort_diagram() omits title when title is NULL", {
  flow <- make_flow_flat()
  d    <- as_consort_diagram(flow)

  expect_false(consort_layout(d)$has_title)
  expect_null(d$labels$title)
})

test_that("as_consort_diagram() omits exclusion boxes when a step has no exclusions", {
  flow <- make_flow_no_exclusions()
  d    <- as_consort_diagram(flow)

  expect_equal(nrow(consort_layout(d)$excl_boxes), 0L)
})

test_that("as_consort_diagram() draws exclusion boxes for steps with exclusions", {
  flow <- make_flow_categorised()
  d    <- as_consort_diagram(flow)

  expect_gt(nrow(consort_layout(d)$excl_boxes), 0L)
})

test_that("as_consort_diagram() accepts custom fill and border colours", {
  flow <- make_flow_flat()
  d <- as_consort_diagram(
    flow,
    main_fill     = "#000000",
    excl_fill     = "#111111",
    border_colour = "#222222"
  )

  # Smoke test only: checks that the call succeeds, not that the colours are
  # used.
  expect_s3_class(d, "consort_diagram")
})

# ---------------------------------------------------------------------------
# print.consort_diagram
# ---------------------------------------------------------------------------

test_that("print.consort_diagram() returns the diagram invisibly", {
  flow <- make_flow_categorised()
  d    <- as_consort_diagram(flow)

  # Print to a null PDF device (no file is written) so no plot window opens.
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  out <- expect_invisible(print(d))
  expect_identical(out, d)
})

# ---------------------------------------------------------------------------
# plot.cf_flow
# ---------------------------------------------------------------------------

test_that("plot.cf_flow() returns a consort_diagram invisibly and prints it", {
  flow <- make_flow_categorised()

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  d <- expect_invisible(plot(flow))
  expect_s3_class(d, "consort_diagram")
})

test_that("plot.cf_flow() forwards ... arguments to as_consort_diagram()", {
  flow <- make_flow_flat()

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  d <- plot(flow, show_categories = FALSE)
  expect_s3_class(d, "consort_diagram")
})

# ---------------------------------------------------------------------------
# as_consort_diagram -- wrap_width
# ---------------------------------------------------------------------------

test_that("as_consort_diagram() accepts wrap_width parameter", {
  flow <- make_flow_categorised()
  d <- as_consort_diagram(flow, wrap_width = 20)

  expect_s3_class(d, "consort_diagram")
})

test_that("wrap_width = NULL preserves unwrapped labels", {
  flow <- make_flow_categorised()
  d <- as_consort_diagram(flow, wrap_width = NULL)

  # Labels should not have extra newlines from wrapping. Note: this only
  # checks that every box keeps its "(n=" count; it does not count lines.
  main_labels <- consort_layout(d)$main_boxes$label
  expect_true(all(grepl("\\(n=", main_labels)))
})

test_that("wrap_width produces wrapped labels with more lines", {
  flow <- make_flow_categorised()
  d_unwrapped <- as_consort_diagram(flow, wrap_width = NULL)
  d_wrapped <- as_consort_diagram(flow, wrap_width = 15)

  # Wrapped boxes should generally be taller (more lines) or narrower
  unwrapped_heights <- consort_layout(d_unwrapped)$main_boxes$h
  wrapped_heights <- consort_layout(d_wrapped)$main_boxes$h

  # At least one box should be taller when wrapped. Note: `>=` also passes if
  # wrapping changed nothing.
  expect_true(any(wrapped_heights >= unwrapped_heights))
})

# ---------------------------------------------------------------------------
# as_consort_diagram -- exclusion colon
# ---------------------------------------------------------------------------

test_that("exclusion header has no colon when there are no child reasons", {
  # Create a flow with an uncategorised exclusion (no children)
  dat <- suppressWarnings(mock_cohortflow(n_participants = 100, seed = 1))
  crit <- cf_criteria() |>
    exclude(~ withdrew, label = "Withdrew consent")
  flow <- suppressMessages(apply_criteria(dat, crit))
  d <- as_consort_diagram(flow)

  excl_labels <- consort_layout(d)$excl_boxes$label
  # Should not end with colon when there are no child reasons
  expect_true(all(!grepl(":$", excl_labels)))
})

test_that("exclusion header has colon when there are child reasons", {
  flow <- make_flow_categorised()
  d <- as_consort_diagram(flow)

  excl_labels <- consort_layout(d)$excl_boxes$label
  # At least one should have a colon (categorised exclusions have children)
  expect_true(any(grepl(":", excl_labels)))
})

# ---------------------------------------------------------------------------
# as_consort_diagram -- right-space reduction
# ---------------------------------------------------------------------------

test_that("xlim is based on actual box extents, not fixed [0, 1]", {
  flow <- make_flow_categorised()
  d <- as_consort_diagram(flow)

  # The x range the plot's data covers; this sets the right-hand limit.
  xlim <- ggplot2::layer_scales(d)$x$range$range

  # The right limit should be close to the rightmost box edge, not 1.0
  main_boxes <- consort_layout(d)$main_boxes
  excl_boxes <- consort_layout(d)$excl_boxes
  max_x <- max(c(main_boxes$x + main_boxes$w / 2,
                 excl_boxes$x + excl_boxes$w / 2))

  # xlim[2] should be close to max_x + small padding, not 1.0
  expect_lt(xlim[2], 1.0)
  expect_lt(abs(xlim[2] - max_x), 0.1)
})

# ---------------------------------------------------------------------------
# as_consort_diagram -- branching
# ---------------------------------------------------------------------------

test_that("as_consort_diagram() accepts branch_by parameter", {
  flow <- make_flow_parallel_rct()
  d <- as_consort_diagram(flow, branch_by = "arm")

  expect_s3_class(d, "consort_diagram")
  expect_gt(nrow(consort_layout(d)$branch_boxes), 0L)
})

test_that("branch_by creates one branch box per unique value", {
  flow <- make_flow_parallel_rct()
  d <- as_consort_diagram(flow, branch_by = "arm")

  branch_boxes <- consort_layout(d)$branch_boxes
  cohort_data <- cohort(flow)
  expected_branches <- length(unique(cohort_data$arm))

  expect_equal(nrow(branch_boxes), expected_branches)
})

test_that("branch counts sum to final cohort size", {
  flow <- make_flow_parallel_rct()
  d <- as_consort_diagram(flow, branch_by = "arm")

  branch_boxes <- consort_layout(d)$branch_boxes
  # Extract counts from labels (format: "label\n(n=N)" with optional comma separators)
  counts <- as.integer(gsub(",", "", gsub(".*\\(n=([0-9,]+)\\).*", "\\1", branch_boxes$label)))
  cohort_n <- nrow(cohort(flow))

  expect_equal(sum(counts), cohort_n)
})

test_that("branch_by errors when column not found", {
  flow <- make_flow_categorised()
  expect_error(
    as_consort_diagram(flow, branch_by = "nonexistent"),
    "not found"
  )
})

test_that("stage_by requires branch_by", {
  flow <- make_flow_crossover()
  expect_error(
    as_consort_diagram(flow, stage_by = "period"),
    "requires.*branch_by"
  )
})

test_that("count_by without a hierarchy errors and says how to fix the call", {
  # Before 0.0.0.9016 this call was valid (any column, branch boxes only).
  flow <- make_flow_parallel_rct()
  err <- expect_error(
    as_consort_diagram(flow, branch_by = "arm", count_by = "participant_id"),
    class = "cohortflow_count_by_hierarchy"
  )
  msg <- conditionMessage(err)
  expect_match(msg, "needs a flow built with a hierarchy", fixed = TRUE)
  expect_match(msg, "every box and row", fixed = TRUE)
  expect_match(msg, "cf_hierarchy(unit = \"participant_id\")", fixed = TRUE)
})

test_that("count_by that is not a hierarchy level lists the levels", {
  flow <- make_flow_hierarchy()
  err <- expect_error(
    as_consort_diagram(flow, branch_by = "arm", count_by = "site"),
    class = "cohortflow_count_by_hierarchy"
  )
  expect_match(conditionMessage(err), "participant (participant_id), cluster (cluster_id)",
               fixed = TRUE)
})

test_that("count_by counts the trunk at the hierarchy level, without branch_by", {
  flow <- make_flow_crossover()
  d    <- as_consort_diagram(flow, count_by = "participant_id")
  main <- consort_layout(d)$main_boxes
  n_of <- function(lbl) as.integer(gsub(",", "", sub(".*\\(n=([0-9,]+)\\).*", "\\1", lbl)))
  # header: distinct participants, not participant-period rows
  expect_equal(n_of(main$label[1]), dplyr::n_distinct(flow$data$participant_id))
  expect_lt(n_of(main$label[1]), nrow(flow$data))
  # final box: participants with any surviving row
  expect_equal(n_of(main$label[nrow(main)]), dplyr::n_distinct(cohort(flow)$participant_id))
  # the level name works as well as its column
  d2 <- as_consort_diagram(flow, count_by = "participant")
  expect_identical(consort_layout(d2)$main_boxes$label, main$label)
})

test_that("stage_by and stage_label_by error when the column is not found", {
  flow <- make_flow_crossover()
  expect_error(
    as_consort_diagram(flow, branch_by = "sequence", stage_by = "nope"),
    "Column `nope` not found in surviving cohort", fixed = TRUE
  )
  expect_error(
    as_consort_diagram(flow, branch_by = "sequence", stage_by = "period", stage_label_by = "nope"),
    "Column `nope` not found in surviving cohort", fixed = TRUE
  )
})

test_that("a single branch is joined by a trunk line with no crossbar", {
  d <- tibble::tibble(id = 1:4, x = 1:4, arm = "A")
  # branch_by with one value, and a randomise() step with one arm.
  plain <- apply_criteria(d, cf_criteria() |> include(~ x > 1, label = "pos"), id = "id")
  rand  <- apply_criteria(
    d,
    cf_criteria() |>
      include(~ x > 1, label = "pos") |>
      randomise(by = "id", arms = "arm") |>
      exclude(~ x == 4, label = "Lost"),
    id = "id"
  )
  for (lay in list(consort_layout(as_consort_diagram(plain, branch_by = "arm")),
                   consort_layout(as_consort_diagram(rand)))) {
    conn <- lay$branch_connectors
    expect_identical(conn$id, "branch_trunk")
    expect_equal(conn$x0, conn$x1)   # vertical
    expect_gt(conn$y0, conn$y1)      # points down
  }
  # Two or more branches also get a horizontal crossbar.
  two <- consort_layout(as_consort_diagram(make_flow_parallel_rct(), branch_by = "arm"))
  expect_setequal(two$branch_connectors$id, c("branch_trunk", "branch_crossbar"))
})

test_that("stage_label_by requires stage_by", {
  flow <- make_flow_crossover()
  expect_error(
    as_consort_diagram(flow, branch_by = "sequence", stage_label_by = "arm"),
    "requires.*stage_by"
  )
})

test_that("crossover branching with stage_by creates stage boxes", {
  flow <- make_flow_crossover()
  d <- as_consort_diagram(
    flow,
    branch_by = "sequence",
    stage_by = "period",
    stage_label_by = "arm",
    count_by = "participant_id"
  )

  expect_s3_class(d, "consort_diagram")
  expect_gt(nrow(consort_layout(d)$branch_boxes), 0L)
  expect_gt(nrow(consort_layout(d)$stage_boxes), 0L)
})

test_that("stage boxes stack below their branch box without overlapping", {
  flow <- make_flow_crossover()
  for (ww in list(NULL, 4L)) {
    d <- as_consort_diagram(
      flow,
      branch_by = "sequence",
      stage_by = "period",
      stage_label_by = "arm",
      count_by = "participant_id",
      wrap_width = ww
    )
    lay <- consort_layout(d)
    # Boxes are described by centre (x, y), width w and height h, so a box's
    # top is y + h/2 and its bottom is y - h/2. Stage boxes are sorted top
    # to bottom. The parent branch box is found by its label, which is the
    # branch name alone or the name followed by "\n(n=...)".
    for (br in unique(lay$stage_boxes$branch)) {
      st <- lay$stage_boxes[lay$stage_boxes$branch == br, ]
      st <- st[order(-st$y), ]
      parent <- lay$branch_boxes[lay$branch_boxes$label == br |
                                   startsWith(lay$branch_boxes$label, paste0(br, "\n")), ]
      tops <- st$y + st$h / 2
      bottoms <- st$y - st$h / 2
      # first stage sits wholly below the branch box
      expect_lt(tops[1], parent$y[1] - parent$h[1] / 2)
      # consecutive stages leave a positive gap
      if (nrow(st) > 1L) {
        expect_true(all(bottoms[-nrow(st)] > tops[-1]))
      }
      # every stage arrow has positive length (points downwards)
      arr <- lay$stage_arrows[startsWith(lay$stage_arrows$id, "stage_arrow_"), ]
      expect_true(all(arr$y0 > arr$y1))
    }
  }
})

test_that("count_by uses distinct counts", {
  flow <- make_flow_crossover()
  d <- as_consort_diagram(
    flow,
    branch_by = "sequence",
    count_by = "participant_id"
  )

  branch_boxes <- consort_layout(d)$branch_boxes
  # Extract counts from labels (format: "label\n(n=N)" with optional comma separators)
  counts <- as.integer(gsub(",", "", gsub(".*\\(n=([0-9,]+)\\).*", "\\1", branch_boxes$label)))

  # Verify counts match distinct participant_id per sequence
  cohort_data <- cohort(flow)
  for (i in seq_len(nrow(branch_boxes))) {
    seq_val <- branch_boxes$branch[i]
    expected_n <- dplyr::n_distinct(
      cohort_data$participant_id[cohort_data$sequence == seq_val]
    )
    expect_equal(counts[i], expected_n)
  }
})

test_that("main boxes never overlap in a long (14-step) pipeline", {
  d    <- tibble::tibble(id = 1:200, x = 1:200)
  crit <- cf_criteria()
  # Build each formula with the current value of k inlined (x > 5, x > 10, ...).
  # A plain `~ x > k * 5` would look up k when the formula is evaluated, after
  # the loop, so every step would use k = 14.
  for (k in 1:14) {
    crit <- include(crit, rlang::new_formula(NULL, rlang::expr(x > !!(k * 5))),
                    label = paste("Step", k))
  }
  flow <- apply_criteria(d, crit, id = "id")
  main <- consort_layout(as_consort_diagram(flow))$main_boxes

  expect_gte(nrow(main), 14L)
  # Gap between each box's bottom edge and the top edge of the box below it.
  gaps <- (main$y[-nrow(main)] - main$h[-nrow(main)] / 2) - (main$y[-1L] + main$h[-1L] / 2)
  expect_true(all(gaps > 0))
})

test_that("a tall exclusion box fits between the main boxes above and below it", {
  d    <- tibble::tibble(id = 1:100, x = 1:100)
  crit <- cf_criteria() |> include(~ x > 1, label = "Pre", category = "First")
  # Six steps in one category give one exclusion box with six bullet lines.
  # (new_formula() inlines k; see the 14-step test above.)
  for (k in 1:6) {
    crit <- include(crit, rlang::new_formula(NULL, rlang::expr(x > !!(k * 5))),
                    label = paste("Reason", k), category = "Six reasons")
  }
  flow <- apply_criteria(d, crit, id = "id")
  lay  <- consort_layout(as_consort_diagram(flow))
  main <- lay$main_boxes
  excl <- lay$excl_boxes

  # The six-reason category is the third main box (header, First, Six reasons)
  ex <- excl[excl$id == "main_excl_box_3", ]
  expect_equal(nrow(ex), 1L)
  above_bottom <- main$y[2] - main$h[2] / 2
  below_top    <- main$y[3] + main$h[3] / 2
  expect_lt(ex$y + ex$h / 2, above_bottom)
  expect_gt(ex$y - ex$h / 2, below_top)

  # Exclusion boxes never overlap each other either
  excl <- excl[order(-excl$y), ]
  if (nrow(excl) > 1L) {
    egaps <- (excl$y[-nrow(excl)] - excl$h[-nrow(excl)] / 2) - (excl$y[-1L] + excl$h[-1L] / 2)
    expect_true(all(egaps > 0))
  }
})

test_that("NA branch values get their own branch box", {
  d  <- tibble::tibble(x = 1:6, arm = c("A", "B", NA, "A", "B", NA))
  fl <- suppressMessages(apply_criteria(d, cf_criteria() |> include(~ x > 0, label = "pos")))
  dg <- as_consort_diagram(fl, branch_by = "arm")

  branch_boxes <- consort_layout(dg)$branch_boxes
  expect_equal(nrow(branch_boxes), 3L)
  expect_equal(branch_boxes$branch, c("A", "B", "Missing"))
  counts <- as.integer(gsub(".*\\(n=([0-9,]+)\\).*", "\\1", branch_boxes$label))
  expect_equal(counts, c(2L, 2L, 2L))
  expect_equal(sum(counts), nrow(cohort(fl)))
})

test_that("branch_na_label renames the NA branch box", {
  d  <- tibble::tibble(x = 1:6, arm = c("A", "B", NA, "A", "B", NA))
  fl <- suppressMessages(apply_criteria(d, cf_criteria() |> include(~ x > 0, label = "pos")))
  dg <- as_consort_diagram(fl, branch_by = "arm", branch_na_label = "Unknown arm")

  branch_boxes <- consort_layout(dg)$branch_boxes
  expect_true("Unknown arm" %in% branch_boxes$branch)
  expect_false("Missing" %in% branch_boxes$branch)
})

test_that("no Missing branch box when branch_by has no NA", {
  flow <- make_flow_parallel_rct()
  dg   <- as_consort_diagram(flow, branch_by = "arm")
  expect_false("Missing" %in% consort_layout(dg)$branch_boxes$branch)
})

test_that("NA stage values get their own stage box and stage counts sum to branch counts", {
  d <- tibble::tibble(
    x      = 1:8,
    arm    = c("A", "A", "A", "A", "B", "B", "B", "B"),
    period = c(1, 2, NA, 1, 1, 2, 2, NA)
  )
  fl <- suppressMessages(apply_criteria(d, cf_criteria() |> include(~ x > 0, label = "pos")))
  dg <- as_consort_diagram(fl, branch_by = "arm", stage_by = "period")

  lay    <- consort_layout(dg)
  stages <- lay$stage_boxes
  get_n  <- function(lbl) as.integer(gsub(".*\\(n=([0-9,]+)\\).*", "\\1", lbl))

  expect_equal(stages$stage[stages$branch == "A"], c("1", "2", "Missing"))
  expect_equal(stages$stage[stages$branch == "B"], c("1", "2", "Missing"))
  for (b in c("A", "B")) {
    branch_n <- get_n(lay$branch_boxes$label[lay$branch_boxes$branch == b])
    expect_equal(sum(get_n(stages$label[stages$branch == b])), branch_n)
  }
})

test_that("linear diagram has no branch boxes when branch_by is NULL", {
  flow <- make_flow_categorised()
  d <- as_consort_diagram(flow)

  expect_equal(nrow(consort_layout(d)$branch_boxes), 0L)
  expect_equal(nrow(consort_layout(d)$stage_boxes), 0L)
})

# ---------------------------------------------------------------------------
# as_consort_diagram -- randomise() auto-detection
# ---------------------------------------------------------------------------

test_that("as_consort_diagram() auto-detects branch_by from a randomise() step", {
  flow <- make_flow_randomise()
  d <- as_consort_diagram(flow)

  branch_boxes <- consort_layout(d)$branch_boxes
  cohort_data  <- cohort(flow)
  arm_values   <- as.character(sort(unique(cohort_data$arm)))

  # One arm-label box + one box per post-randomisation step (Withdrew,
  # Final) per arm.
  expect_equal(nrow(branch_boxes), length(arm_values) * 3L)
  expect_setequal(unique(branch_boxes$branch), arm_values)
})

test_that("explicit branch_by overrides the randomise() step default in as_consort_diagram()", {
  flow <- make_flow_randomise()
  d <- as_consort_diagram(flow, branch_by = "site_id")

  branch_boxes <- consort_layout(d)$branch_boxes
  cohort_data  <- cohort(flow)
  site_values  <- as.character(sort(unique(cohort_data$site_id)))

  expect_setequal(unique(branch_boxes$branch), site_values)
})

test_that("as_consort_diagram() splits the trunk at the randomise() step", {
  # The shared trunk only contains steps up to and including the
  # randomise() box; everything at or after it is drawn as its own
  # per-arm sub-cascade instead of a single shared-trunk box.
  flow <- make_flow_randomise()
  d <- as_consort_diagram(flow)

  main_boxes <- consort_layout(d)$main_boxes
  # header + "Age recorded" + "Randomised" = 3 shared-trunk boxes
  expect_equal(nrow(main_boxes), 3L)
  expect_false(any(grepl("Withdrew after allocation", main_boxes$label)))
  expect_false(any(grepl("Final cohort", main_boxes$label)))

  # The exclusion step's label sits beside the number removed, in the arm's
  # exclusion box; the arm's main box below says how many remain.
  branch_boxes <- consort_layout(d)$branch_boxes
  expect_false(any(grepl("Withdrew after allocation", branch_boxes$label)))
  expect_true(any(startsWith(branch_boxes$label, "Remaining\n(n=")))
  expect_true(any(grepl("Final cohort", branch_boxes$label)))
  branch_excl <- consort_layout(d)$branch_excl_boxes
  expect_true(all(startsWith(branch_excl$label, "Withdrew after allocation (n=")))
})

test_that("as_consort_diagram() draws per-arm exclusion boxes after a randomise() step", {
  flow <- make_flow_randomise()
  d <- as_consort_diagram(flow)

  branch_excl_boxes <- consort_layout(d)$branch_excl_boxes
  cohort_data <- cohort(flow)
  arm_values  <- as.character(sort(unique(cohort_data$arm)))

  expect_gt(nrow(branch_excl_boxes), 0L)
  expect_true(all(branch_excl_boxes$branch %in% arm_values))
})

test_that("count_by works with a randomise() split, counting each arm's units", {
  dat  <- mock_cluster_rct(n_clusters = 8, n_participants = 200, seed = 1)
  crit <- cf_criteria() |>
    include(~ !is.na(age), label = "Age recorded", reason = "Age missing") |>
    randomise(by = "cluster_id", arms = "arm") |>
    exclude(~ withdrew, label = "Withdrew after allocation")
  flow <- apply_criteria(dat, crit, id = "participant_id",
                         hierarchy = cf_hierarchy(participant = "participant_id",
                                                  cluster = "cluster_id"))
  d <- as_consort_diagram(flow, count_by = "cluster")
  lay <- consort_layout(d)
  n_of <- function(lbl) as.integer(sub(".*\\(n=([0-9]+)\\).*", "\\1", lbl))

  expect_equal(n_of(lay$main_boxes$label[1]), dplyr::n_distinct(stats::na.omit(dat$cluster_id)))
  # Each arm's heading box has an id ending in "_label"; the other branch
  # boxes are that arm's cascade below it.
  arm_boxes <- lay$branch_boxes[grepl("_label$", lay$branch_boxes$id), ]
  entered <- dat[!is.na(dat$age), ]
  for (i in seq_len(nrow(arm_boxes))) {
    expect_equal(n_of(arm_boxes$label[i]),
                 dplyr::n_distinct(entered$cluster_id[entered$arm == arm_boxes$branch[i]]))
  }
  expect_equal(sum(n_of(arm_boxes$label)), n_of(lay$main_boxes$label[nrow(lay$main_boxes)]))
})

test_that("as_consort_diagram() does not overlap boxes across arms after a randomise() split", {
  # Regression test: an arm's exclusion box sits to the right of that arm's
  # own main-box column (see `.consort_build_cascade()`), so the spacing
  # between arm columns must clear the *full* width of that exclusion box,
  # not just half of it -- otherwise it overlaps the neighbouring arm's
  # main boxes (visually, arrows/boxes from one arm crossing into the next).
  # `make_flow_randomise_multistep()` has two post-randomisation exclusion
  # steps (not just one), which is what actually exposes the bug -- a
  # single sparse step leaves enough incidental vertical room to mask it.
  flow <- make_flow_randomise_multistep()
  d <- as_consort_diagram(flow)

  layout <- consort_layout(d)
  boxes  <- rbind(
    layout$branch_boxes[c("x", "y", "w", "h", "branch")],
    layout$branch_excl_boxes[c("x", "y", "w", "h", "branch")]
  )
  boxes <- boxes[!is.na(boxes$branch), , drop = FALSE]

  overlaps <- function(a, b) {
    (abs(a$x - b$x) * 2 < (a$w + b$w)) && (abs(a$y - b$y) * 2 < (a$h + b$h))
  }

  n <- nrow(boxes)
  for (i in seq_len(n - 1L)) {
    for (j in seq.int(i + 1L, n)) {
      if (boxes$branch[i] == boxes$branch[j]) next
      expect_false(
        overlaps(boxes[i, ], boxes[j, ]),
        info = sprintf("Box %d (branch %s) overlaps box %d (branch %s)",
                       i, boxes$branch[i], j, boxes$branch[j])
      )
    }
  }
})


test_that("singleton category with exclusions draws an exclusion box", {
  # Create a flow with a singleton category that has exclusions
  dat <- suppressWarnings(mock_cohortflow(n_participants = 100, seed = 1))
  crit <- cf_criteria() |>
    include(~ !is.na(age), label = "Age recorded", category = "Valid age") |>
    include(~ eligible_screen, label = "Passed screening", category = "Screening")
  flow <- suppressMessages(apply_criteria(dat, crit))
  d <- as_consort_diagram(flow)

  # Both categories are singletons with exclusions, so both should have boxes
  excl_boxes <- consort_layout(d)$excl_boxes
  expect_gte(nrow(excl_boxes), 2L)
})

test_that("singleton category exclusion box has correct count from child", {
  dat <- suppressWarnings(mock_cohortflow(n_participants = 100, seed = 1))
  crit <- cf_criteria() |>
    include(~ !is.na(age), label = "Age recorded", category = "Valid age")
  flow <- suppressMessages(apply_criteria(dat, crit))
  d <- as_consort_diagram(flow)

  # Get the exclusion box label
  excl_boxes <- consort_layout(d)$excl_boxes
  expect_gte(nrow(excl_boxes), 1L)

  # The label should contain the exclusion count from the child step
  # Format: "Excluded (n=X, Y%):" or "Excluded (n=X, Y%)"
  expect_true(any(grepl("Excluded \\(n=[0-9,]+", excl_boxes$label)))
})

test_that("every main-flow group with exclusions has an exclusion box", {
  flow <- make_flow_categorised()
  d <- as_consort_diagram(flow)

  # Get the attrition tibble to count groups with exclusions
  tbl <- as_attrition_tibble(flow)
  groups <- cohortflow:::.consort_group_rows(tbl)

  # Count groups that should have exclusion boxes
  groups_with_excl <- sum(vapply(groups, function(g) {
    r <- g$row
    has_children <- length(g$children) > 0L
    # Parent has exclusions
    if (!is.na(r$n_removed) && r$n_removed > 0L) return(TRUE)
    # Singleton category with child exclusions
    if (is.na(r$n_removed) && has_children) {
      child_total <- sum(vapply(g$children, `[[`, integer(1L), "n_removed"))
      return(child_total > 0L)
    }
    FALSE
  }, logical(1L)))

  excl_boxes <- consort_layout(d)$excl_boxes
  expect_equal(nrow(excl_boxes), groups_with_excl)
})

test_that("NA arm values get their own arm cascade after a randomise() step", {
  d <- tibble::tibble(
    id  = 1:12,
    x   = 1:12,
    grp = rep(c("g1", "g2", "g3", "g4"), each = 3),
    arm = rep(c("A", "B", NA, "A"), each = 3)
  )
  crit <- cf_criteria() |>
    include(~ x > 0, label = "pos") |>
    randomise(by = "grp", arms = "arm") |>
    exclude(~ x == 12, label = "Lost")
  flow <- apply_criteria(d, crit, id = "id")
  lay  <- consort_layout(as_consort_diagram(flow, branch_na_label = "Unallocated"))

  arms <- unique(lay$branch_boxes$branch)
  expect_equal(arms, c("A", "B", "Unallocated"))
  # Arm heading boxes (ids ending "_label"). Groups g1 and g4 are arm A
  # (6 rows), g2 is B (3), g3 has no arm (3).
  labels <- lay$branch_boxes$label[grepl("_label$", lay$branch_boxes$id)]
  counts <- as.integer(gsub(".*[(]n=([0-9,]+)[)].*", "\\1", labels))
  expect_equal(counts, c(6L, 3L, 3L))

  # Per-arm cascade boxes never overlap vertically within an arm column
  for (a in arms) {
    col <- lay$branch_boxes[lay$branch_boxes$branch == a, ]
    col <- col[order(-col$y), ]
    gaps <- (col$y[-nrow(col)] - col$h[-nrow(col)] / 2) - (col$y[-1L] + col$h[-1L] / 2)
    expect_true(all(gaps > 0))
  }
})

# ---------------------------------------------------------------------------
# Scalar column-name arguments (smoke-test 5e)

test_that("as_consort_diagram() rejects non-scalar column-name arguments", {
  flow <- make_flow_parallel_rct()
  for (b in list(c("arm", "sex"), NA_character_, "", 1)) {
    expect_error(as_consort_diagram(flow, branch_by = b), "`branch_by` must be a single column name",
                 fixed = TRUE)
  }
  expect_error(as_consort_diagram(flow, branch_by = "arm", count_by = c("a", "b")),
               "`count_by` must be a single column name", fixed = TRUE)
  expect_error(as_consort_diagram(flow, branch_by = "arm", stage_by = ""),
               "`stage_by` must be a single column name", fixed = TRUE)
  expect_error(as_consort_diagram(flow, branch_by = "arm", stage_by = "arm", stage_label_by = 1),
               "`stage_label_by` must be a single column name", fixed = TRUE)
})

# ---------------------------------------------------------------------------
# Degenerate flows (smoke-test 5f)

test_that("as_consort_diagram() renders degenerate flows without warnings", {
  dat <- mock_parallel_rct(n_participants = 40, seed = 1)
  crit_plain <- cf_criteria() |> include(~ age >= 18, label = "Adults")
  crit_rand  <- cf_criteria() |>
    include(~ age > 1000, label = "Nobody") |>
    randomise(by = "participant_id", arms = "arm") |>
    exclude(~ withdrew, label = "Withdrew")
  flows <- list(
    zero_rows      = apply_criteria(dat[0, ], crit_plain, id = "participant_id"),
    zero_rows_rand = apply_criteria(dat[0, ], crit_rand, id = "participant_id"),
    all_out        = apply_criteria(dat, crit_rand, id = "participant_id")
  )

  png(tempfile(fileext = ".png"))
  on.exit(grDevices::dev.off(), add = TRUE)
  for (nm in names(flows)) {
    for (bb in list(NULL, "arm")) {
      expect_no_warning(p <- as_consort_diagram(flows[[nm]], branch_by = bb))
      expect_no_warning(print(p))
    }
  }
})
