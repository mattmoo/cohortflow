# ===========================================================================
# Narrative text: as_narrative
# ===========================================================================

# A flow shaped like the brief's example: a two-step category with reasons,
# an uncategorised inclusion with a reason, randomisation, then a category of
# post-allocation losses (one with an acronym reason).
make_flow_narrative_example <- function() {
  dat <- mock_parallel_rct(n_participants = 200, seed = 1)
  crit <- cf_criteria() |>
    include(~ !is.na(age), label = "Age recorded", reason = "Age missing", category = "Age") |>
    include(~ age >= 18, label = "Aged 18 or over", reason = "Under 18", category = "Age") |>
    include(~ !is.na(consent_date), label = "Consented", reason = "Did not consent") |>
    randomise(by = "participant_id", arms = "arm") |>
    exclude(~ withdrew, label = "Withdrew consent", category = "Lost") |>
    include(~ baseline_complete, label = "Baseline done", reason = "BMI not recorded",
            category = "Lost")
  apply_criteria(dat, crit, id = "participant_id")
}

# Integers in a narrative, in order (thousands separators removed;
# percentages dropped).
narrative_ints <- function(x) {
  x <- gsub("[0-9.]+%", "", unclass(x))
  as.integer(gsub(",", "", regmatches(x, gregexpr("[0-9][0-9,]*", x))[[1L]]))
}

# Removal counts of the attrition rows the narrative lists, in order: each
# category/step that removed anyone, followed by its child steps that did.
attrition_removal_ints <- function(tbl) {
  groups <- cohortflow:::.consort_group_rows(tbl)
  groups <- groups[-c(1L, length(groups))]
  unlist(lapply(groups, function(g) {
    total <- cohortflow:::.consort_group_removal(g)$n_removed
    if (total == 0L) return(integer(0L))
    kids <- vapply(g$children, `[[`, integer(1L), "n_removed")
    kids <- kids[kids > 0L]
    if (length(kids) > 1L) c(total, kids) else total
  }))
}

# -- Snapshots ---------------------------------------------------------------

test_that("narratives read as expected", {
  expect_snapshot({
    as_narrative(make_flow_categorised())
    as_narrative(make_flow_flat())
    as_narrative(make_flow_randomise_multistep())
    as_narrative(make_flow_no_exclusions())
    as_narrative(make_flow_narrative_example())
  })
})

test_that("bullet style gives one sentence per line", {
  expect_snapshot(as_narrative(make_flow_randomise_multistep(), style = "bullets"))
  x <- as_narrative(make_flow_randomise_multistep(), style = "bullets")
  lines <- strsplit(unclass(x), "\n", fixed = TRUE)[[1L]]
  expect_true(all(startsWith(lines, "- ")))
  prose <- as_narrative(make_flow_randomise_multistep())
  expect_identical(paste(substring(lines, 3L), collapse = " "), unclass(prose)[[1L]])
})

test_that("zero-row and zero-step flows give one sentence", {
  dat <- mock_parallel_rct(n_participants = 50, seed = 1)
  crit <- cf_criteria() |> include(~ !is.na(age), label = "Age recorded")
  zero_rows  <- apply_criteria(dat[0, ], crit, id = "participant_id")
  zero_steps <- apply_criteria(dat, cf_criteria(), id = "participant_id")
  expect_snapshot({
    as_narrative(zero_rows)
    as_narrative(zero_steps)
  })
  expect_identical(
    unclass(as_narrative(zero_rows))[[1L]],
    "Of 0 participants assessed for eligibility, none were excluded."
  )
})

# -- Return value ------------------------------------------------------------

test_that("returns a cf_narrative string and prints it invisibly", {
  x <- as_narrative(make_flow_flat())
  expect_s3_class(x, c("cf_narrative", "character"), exact = TRUE)
  expect_length(x, 1L)
  out <- utils::capture.output(res <- withVisible(print(x)))
  expect_false(res$visible)
  expect_identical(res$value, x)
  expect_true(all(nchar(out) <= getOption("width")))
})

test_that("knit_print inserts the text as-is", {
  skip_if_not_installed("knitr")
  x <- as_narrative(make_flow_flat())
  out <- knitr::knit_print(x)
  expect_s3_class(out, "knit_asis")
  expect_match(out, unclass(x), fixed = TRUE)
})

test_that("arguments are checked", {
  flow <- make_flow_flat()
  expect_error(as_narrative(list()), "cf_flow", class = "rlang_error")
  expect_error(as_narrative(flow, unit = ""), "`unit` must be a single non-empty string")
  expect_error(as_narrative(flow, assessed_label = c("a", "b")), "`assessed_label`")
  expect_error(as_narrative(flow, big_mark = NA_character_), "`big_mark` must be a single string")
  expect_error(as_narrative(flow, digits = 1.5), "`digits`")
  expect_error(as_narrative(flow, digits = -1), "`digits`")
  expect_error(as_narrative(flow, show_categories = NA), "`show_categories` must be TRUE or FALSE")
  expect_error(as_narrative(flow, style = "table"), class = "error")
})

# -- Sentences and wording -----------------------------------------------------

test_that("show_categories = FALSE gives one sentence per step", {
  flow <- make_flow_categorised()
  # Sentences are counted as ". " separators + 1. The check is only that the
  # per-step version has more sentences than the per-category one.
  n_sentences <- function(x) length(gregexpr("\\. ", unclass(x))[[1L]]) + 1L
  expect_gt(n_sentences(as_narrative(flow, show_categories = FALSE)),
            n_sentences(as_narrative(flow)))
})

test_that("removal text is the reason, the exclude label, or 'not meeting'", {
  dat <- mock_parallel_rct(n_participants = 200, seed = 1)
  crit <- cf_criteria() |>
    include(~ !is.na(age), label = "Age recorded", reason = "Age missing") |>
    include(~ age >= 18, label = "Aged 18 or over") |>
    exclude(~ withdrew, label = "Withdrew consent")
  flow <- apply_criteria(dat, crit, id = "participant_id")
  withr::local_options(cohortflow.warn_missing_reason = TRUE)
  expect_no_warning(x <- as_narrative(flow))
  expect_match(x, "(age missing)", fixed = TRUE)
  expect_match(x, "(not meeting \"Aged 18 or over\")", fixed = TRUE)
  expect_match(x, "(withdrew consent)", fixed = TRUE)
  expect_no_match(x, "Age recorded", fixed = TRUE)
})

test_that("an include step without a reason inside a category does not warn", {
  withr::local_options(cohortflow.warn_missing_reason = TRUE)
  expect_no_warning(x <- as_narrative(make_flow_categorised()))
  expect_match(x, "not meeting \"Adults only\" (n = ", fixed = TRUE)
})

test_that("lowercase_reasons lower-cases all but acronyms", {
  flow <- make_flow_narrative_example()
  x <- as_narrative(flow)
  expect_match(x, "age missing (n = ", fixed = TRUE)
  expect_match(x, "BMI not recorded (", fixed = TRUE)
  y <- as_narrative(flow, lowercase_reasons = FALSE)
  expect_match(y, "Age missing (n = ", fixed = TRUE)
  expect_match(y, "BMI not recorded (", fixed = TRUE)
})

test_that("several reasons are listed with an Oxford comma", {
  expect_identical(cohortflow:::.oxford_join("a"), "a")
  expect_identical(cohortflow:::.oxford_join(c("a", "b")), "a and b")
  expect_identical(cohortflow:::.oxford_join(c("a", "b", "c")), "a, b, and c")

  dat <- mock_parallel_rct(n_participants = 300, seed = 1)
  crit <- cf_criteria() |>
    include(~ !is.na(age), label = "Age recorded", reason = "Age missing", category = "Eligible") |>
    include(~ age >= 18, label = "Adult", reason = "Under 18", category = "Eligible") |>
    include(~ eligible_screen, label = "Screened", reason = "Failed screening", category = "Eligible")
  x <- as_narrative(apply_criteria(dat, crit, id = "participant_id"))
  expect_match(x, "age missing \\(n = \\d+\\), under 18 \\(n = \\d+\\), and failed screening \\(n = \\d+\\)")
})

test_that("a single removal reads 'was excluded'", {
  dat <- mock_parallel_rct(n_participants = 50, seed = 1)
  dat$flag <- seq_len(nrow(dat)) == 1L
  flow <- apply_criteria(dat, cf_criteria() |> exclude(~ flag, label = "Flagged"),
                         id = "participant_id")
  expect_match(as_narrative(flow), "1 (2.0%) was excluded (flagged)", fixed = TRUE)
})

test_that("big_mark groups thousands", {
  dat <- mock_parallel_rct(n_participants = 1500, seed = 1)
  flow <- apply_criteria(dat, cf_criteria() |> include(~ !is.na(age), label = "Age recorded"),
                         id = "participant_id")
  expect_match(as_narrative(flow), "Of 1,500 participants", fixed = TRUE)
  expect_match(as_narrative(flow, big_mark = ""), "Of 1500 participants", fixed = TRUE)
})

test_that("unit and assessed_label are used verbatim", {
  x <- as_narrative(make_flow_flat(), unit = "patients", assessed_label = "screened")
  expect_match(x, "^Of 200 patients screened, ")
  expect_match(x, "comprised \\d+ patients")
})

# -- Randomisation -------------------------------------------------------------

test_that("drop_randomise reports everything pooled", {
  x <- as_narrative(make_flow_randomise_multistep(), drop_randomise = TRUE)
  expect_no_match(x, "randomis")
  expect_no_match(x, "Control")
  expect_no_match(x, "Intervention")
})

test_that("nobody removed before randomisation reads 'All N ... were randomised'", {
  dat <- mock_parallel_rct(n_participants = 100, seed = 1)
  crit <- cf_criteria() |>
    randomise(by = "participant_id", arms = "arm") |>
    exclude(~ withdrew, label = "Withdrew")
  x <- as_narrative(apply_criteria(dat, crit, id = "participant_id"))
  expect_match(x, "^All 100 participants assessed for eligibility were randomised to Control")
  expect_match(x, "After randomisation, ")
})

test_that("arm counts match the CONSORT diagram", {
  flow <- make_flow_narrative_example()
  x <- as_narrative(flow)
  layout <- attr(as_consort_diagram(flow), "consort_layout")
  boxes  <- layout$branch_boxes

  # Arm heading boxes have ids ending "_label" and read "<arm>\n(n=<N>)".
  # The narrative should say "<arm> (n = <N>)" for each.
  arm_labels <- boxes$label[grepl("_label$", boxes$id)]
  for (lbl in arm_labels) {
    parts <- strsplit(lbl, "\n", fixed = TRUE)[[1L]]
    n <- sub("^\\(n=(.*)\\)$", "\\1", parts[2L])
    expect_match(x, sprintf("%s (n = %s)", parts[1L], n), fixed = TRUE)
  }

  # The last box of each arm's cascade is the arm's final count.
  for (b in unique(boxes$branch)) {
    arm   <- boxes[boxes$branch == b & !grepl("_label$", boxes$id), , drop = FALSE]
    last  <- arm$label[which.max(as.integer(sub(".*_box_", "", arm$id)))]
    n_end <- sub(".*\\(n=(.*)\\)$", "\\1", last)
    expect_match(x, sprintf("%s in %s", n_end, b), fixed = TRUE)
  }

  # Per-arm removals match the arm exclusion boxes.
  for (lbl in layout$branch_excl_boxes$label) {
    head <- strsplit(lbl, "\n", fixed = TRUE)[[1L]][1L]
    n <- sub("^.*?\\(n=([0-9]+(?:,[0-9]{3})*).*$", "\\1", head, perl = TRUE)
    expect_match(x, sprintf("%s (", n), fixed = TRUE)
  }
})

# -- Agreement with the attrition tibble ---------------------------------------

test_that("numbers agree with as_attrition_tibble()", {
  # Every integer in the paragraph, in order, should be: the number assessed;
  # each removal count; the final n in "leaving N"; and the final n again in
  # the closing "final cohort comprised N" sentence.
  for (flow in list(make_flow_categorised(), make_flow_flat())) {
    tbl  <- as_attrition_tibble(flow)
    ints <- narrative_ints(as_narrative(flow))
    final_n <- tbl$n[tbl$row_type == "final"]
    expect_identical(ints, c(tbl$n[1L], attrition_removal_ints(tbl), final_n, final_n))
  }
})

test_that("count_by counts units and agrees with as_attrition_tibble(count_by = )", {
  flow <- make_flow_crossover()
  tbl  <- as_attrition_tibble(flow, count_by = "participant_id")
  ints <- narrative_ints(as_narrative(flow, count_by = "participant_id"))
  final_n <- tbl$n[tbl$row_type == "final"]
  expect_identical(ints, c(tbl$n[1L], attrition_removal_ints(tbl), final_n, final_n))
  expect_identical(tbl$n[1L], length(unique(flow$data$participant_id)))
  expect_false(identical(narrative_ints(as_narrative(flow))[1L], tbl$n[1L]))
})

test_that("count_by with a randomise() step counts each arm's units as the diagram does", {
  dat  <- mock_cluster_rct(n_clusters = 8, n_participants = 200, seed = 1)
  crit <- cf_criteria() |>
    include(~ !is.na(age), label = "Age recorded", reason = "Age missing") |>
    randomise(by = "cluster_id", arms = "arm") |>
    exclude(~ withdrew, label = "Withdrew after allocation")
  flow <- apply_criteria(dat, crit, id = "participant_id",
                         hierarchy = cf_hierarchy(participant = "participant_id",
                                                  cluster = "cluster_id"))
  x <- as_narrative(flow, count_by = "cluster")

  # The first number is the clusters assessed, not the participants.
  expect_identical(narrative_ints(x)[1L], dplyr::n_distinct(stats::na.omit(dat$cluster_id)))
  # Each arm's "<arm> (n = <N>)" matches the arm heading box of a diagram
  # counted the same way (heading boxes read "<arm>\n(n=<N>)").
  boxes <- attr(as_consort_diagram(flow, count_by = "cluster"), "consort_layout")$branch_boxes
  for (lbl in boxes$label[grepl("_label$", boxes$id)]) {
    parts <- strsplit(lbl, "\n", fixed = TRUE)[[1L]]
    expect_match(x, sprintf("%s (n = %s)", parts[1L], sub("^\\(n=(.*)\\)$", "\\1", parts[2L])),
                 fixed = TRUE)
  }
  # participant_id is the row id, so counting participants changes nothing.
  expect_identical(as_narrative(flow, count_by = "participant"), as_narrative(flow))
})

test_that("count_by without a hierarchy errors as the table does", {
  expect_error(
    as_narrative(make_flow_flat(), count_by = "participant_id"),
    class = "cohortflow_count_by_hierarchy"
  )
})

# -- leaving, stage_labels, leaving_labels, final_sentence ---------------------

# Three pre-randomisation groups (a two-step category and two uncategorised
# steps), no randomise() step.
make_flow_narrative_stages <- function() {
  dat <- mock_parallel_rct(n_participants = 200, seed = 1)
  crit <- cf_criteria() |>
    include(~ !is.na(age), label = "Age recorded", reason = "Age missing", category = "Age") |>
    include(~ age >= 18, label = "Aged 18 or over", reason = "Under 18", category = "Age") |>
    include(~ !is.na(consent_date), label = "Consented", reason = "Did not consent") |>
    exclude(~ withdrew, label = "Withdrew consent")
  apply_criteria(dat, crit, id = "participant_id")
}

test_that("the new arguments' defaults reproduce the current text", {
  for (flow in list(make_flow_narrative_stages(), make_flow_narrative_example(),
                    make_flow_randomise_multistep(), make_flow_no_exclusions())) {
    expect_identical(
      as_narrative(flow, leaving = "last", stage_labels = NULL, leaving_labels = NULL,
                   final_sentence = TRUE),
      as_narrative(flow)
    )
  }
  expect_identical(
    unclass(as_narrative(make_flow_narrative_stages()))[[1L]],
    paste(
      "Of 200 participants assessed for eligibility, 16 (8.0%) were excluded:",
      "age missing (n = 10) and under 18 (n = 6).",
      "A further 41 (22.3%) were excluded (did not consent).",
      "A further 7 (4.9%) were excluded (withdrew consent), leaving 136.",
      "The final cohort comprised 136 participants (68.0% of those assessed)."
    )
  )
})

test_that("leaving = 'all' ends every pre-randomisation sentence with the number left", {
  flow <- make_flow_narrative_stages()
  x <- as_narrative(flow, leaving = "all", style = "bullets")
  lines <- strsplit(unclass(x), "\n", fixed = TRUE)[[1L]]
  expect_length(lines, 4L)
  left <- as.integer(sub(".*, leaving ([0-9]+)\\.$", "\\1", lines[1:3]))
  tbl  <- as_attrition_tibble(flow)
  groups <- cohortflow:::.consort_group_rows(tbl)
  expected <- vapply(groups[2:4], function(g) {
    g$row$n - cohortflow:::.consort_group_removal(g)$n_removed
  }, numeric(1L))
  expect_identical(left, as.integer(expected))
  expect_identical(left, c(184L, 143L, 136L))
  expect_false(grepl("leaving", lines[4L]))

  # Only pre-randomisation sentences gain the clause.
  y <- as_narrative(make_flow_narrative_example(), leaving = "all", style = "bullets")
  y <- strsplit(unclass(y), "\n", fixed = TRUE)[[1L]]
  expect_match(y[1L], ", leaving 184.", fixed = TRUE)
  expect_match(y[2L], ", leaving 143.", fixed = TRUE)
  expect_identical(
    y[-(1:2)],
    strsplit(unclass(as_narrative(make_flow_narrative_example(), style = "bullets")),
             "\n", fixed = TRUE)[[1L]][-(1:2)]
  )
  expect_error(as_narrative(flow, leaving = "some"), class = "error")
})

test_that("stage_labels open the first and later sentences", {
  flow <- make_flow_narrative_stages()
  x <- as_narrative(flow, style = "bullets", stage_labels = c(
    "Age" = "at electronic pre-screening",
    "Withdrew consent" = "Of those remaining"
  ))
  lines <- strsplit(unclass(x), "\n", fixed = TRUE)[[1L]]
  expect_match(lines[1L], paste0(
    "^- Of 200 participants assessed for eligibility, at electronic pre-screening, ",
    "16 \\(8\\.0%\\) were excluded"
  ))
  expect_match(lines[2L], "^- A further 41 \\(22\\.3%\\) were excluded")
  expect_identical(lines[3L],
                   "- Of those remaining, a further 7 (4.9%) were excluded (withdrew consent), leaving 136.")

  # Keyed by step label with show_categories = FALSE.
  y <- as_narrative(flow, show_categories = FALSE,
                    stage_labels = c("Aged 18 or over" = "On age"))
  expect_match(y, "On age, a further 6 (3.2%) were excluded (under 18).", fixed = TRUE)

  # Not applied after randomisation.
  z <- as_narrative(make_flow_narrative_example(),
                    stage_labels = c("Consented" = "At consent"))
  expect_match(z, "At consent, a further 41", fixed = TRUE)
  expect_match(z, "After randomisation, 11 (14.9%) in Control", fixed = TRUE)
})

test_that("leaving_labels follow the count in a leaving clause", {
  flow <- make_flow_narrative_stages()
  labs <- c("Consented" = "who formed the consented cohort",
            "Withdrew consent" = "who were eligible")
  x <- as_narrative(flow, leaving = "all", leaving_labels = labs)
  expect_match(x, "(did not consent), leaving 143 who formed the consented cohort.", fixed = TRUE)
  expect_match(x, "(withdrew consent), leaving 136 who were eligible.", fixed = TRUE)
  expect_match(x, "under 18 (n = 6), leaving 184.", fixed = TRUE)

  # No effect on a sentence without a leaving clause.
  y <- as_narrative(flow, leaving_labels = labs)
  expect_no_match(y, "consented cohort", fixed = TRUE)
  expect_match(y, "leaving 136 who were eligible.", fixed = TRUE)
})

test_that("final_sentence = FALSE leaves off the final-cohort sentence", {
  flow <- make_flow_narrative_stages()
  x <- as_narrative(flow, final_sentence = FALSE)
  expect_no_match(x, "final cohort", fixed = TRUE)
  expect_identical(
    paste(unclass(x), "The final cohort comprised 136 participants (68.0% of those assessed)."),
    unclass(as_narrative(flow))[[1L]]
  )
  expect_match(as_narrative(make_flow_narrative_example(), drop_randomise = TRUE,
                            final_sentence = FALSE),
               "leaving 122\\.$")
})

test_that("final_sentence = FALSE errors when the paragraph would not end with the final n", {
  expect_error(as_narrative(make_flow_narrative_example(), final_sentence = FALSE),
               "randomise\\(\\) step", class = "rlang_error")
  expect_error(as_narrative(make_flow_no_exclusions(), final_sentence = FALSE),
               "nobody is excluded", class = "rlang_error")
  expect_error(as_narrative(make_flow_flat(), final_sentence = NA),
               "`final_sentence` must be TRUE or FALSE")
})

test_that("stage_labels and leaving_labels are checked", {
  flow <- make_flow_narrative_stages()
  expect_error(as_narrative(flow, stage_labels = "x"), "`stage_labels` must be NULL or a named")
  expect_error(as_narrative(flow, stage_labels = c(Age = NA_character_)), "`stage_labels`")
  expect_error(as_narrative(flow, stage_labels = c(Age = "")), "`stage_labels`")
  expect_error(as_narrative(flow, leaving_labels = c(Age = "a", Age = "b")), "`leaving_labels`")
  expect_error(as_narrative(flow, leaving_labels = list(Age = "a")), "`leaving_labels`")
})

test_that("unknown label names warn and are ignored", {
  flow <- make_flow_narrative_stages()
  expect_warning(
    x <- as_narrative(flow, stage_labels = c("Age" = "at screening", "Nope" = "x")),
    "`stage_labels`.*\"Nope\""
  )
  expect_identical(x, as_narrative(flow, stage_labels = c("Age" = "at screening")))
  expect_warning(as_narrative(flow, leaving_labels = c("Nope" = "x", "Nah" = "y")),
                 "names in `leaving_labels`.*\"Nope\", \"Nah\"")
  # A post-randomisation label is unknown unless randomisation is dropped.
  ex <- make_flow_narrative_example()
  expect_warning(as_narrative(ex, stage_labels = c("Lost" = "x")), "\"Lost\"")
  expect_no_warning(as_narrative(ex, drop_randomise = TRUE, stage_labels = c("Lost" = "x")))
  # A pre-randomisation step that removed nobody is known.
  expect_no_warning(as_narrative(make_flow_no_exclusions(), stage_labels = stats::setNames(
    "x", as_attrition_tibble(make_flow_no_exclusions())$label[2L]
  )))
})
