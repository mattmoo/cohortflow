# Writing the methods paragraph

``` r

library(cohortflow)

dat <- mock_parallel_rct(n_participants = 300, seed = 2024)
crit <- cf_criteria() |>
  include(~ !is.na(age), label = "Age recorded", reason = "Age missing", category = "Age") |>
  include(~ age >= 18, label = "Aged 18 or over", reason = "Under 18", category = "Age") |>
  include(~ eligible_screen, label = "Passed screening", reason = "Failed screening") |>
  include(~ !is.na(consent_date), label = "Consented", reason = "Did not consent") |>
  randomise(by = "participant_id", arms = "arm") |>
  exclude(~ withdrew, label = "Withdrew consent") |>
  include(~ baseline_complete, label = "Baseline complete", reason = "Baseline incomplete")
flow <- apply_criteria(dat, crit, id = "participant_id")
```

Most papers describe participant flow twice: once in a table or CONSORT
diagram, and once in words in the methods or results.
[`as_narrative()`](https://mattmoo.github.io/cohortflow/reference/as_narrative.md)
writes the words. Its numbers come from
[`as_attrition_tibble()`](https://mattmoo.github.io/cohortflow/reference/as_attrition_tibble.md),
and after a
[`randomise()`](https://mattmoo.github.io/cohortflow/reference/randomise.md)
step from the same per-arm counts that
[`as_consort_diagram()`](https://mattmoo.github.io/cohortflow/reference/as_consort_diagram.md)
uses, so the paragraph always agrees with the table and the diagram.

Treat the output as a first draft. It gets the numbers right, but you
should still read it and edit it to suit the journal’s style.

## The default paragraph

``` r

as_narrative(flow)
```

Of 300 participants assessed for eligibility, 21 (7.0%) were excluded:
age missing (n = 15) and under 18 (n = 6). A further 26 (9.3%) were
excluded (failed screening). A further 27 (10.7%) were excluded (did not
consent), leaving 226. The remaining 226 were randomised to Control (n =
121) and Intervention (n = 105). After randomisation, 3 (2.5%) in
Control and 5 (4.8%) in Intervention were excluded (withdrew consent). A
further 11 (9.3%) in Control and 12 (12.0%) in Intervention were
excluded (baseline incomplete). The final cohort comprised 195
participants (65.0% of those assessed): 107 in Control and 88 in
Intervention.

In an R Markdown or Quarto document the text is inserted as an ordinary
paragraph, as above. At the console it prints wrapped to the console
width. Use [`as.character()`](https://rdrr.io/r/base/character.html) to
get the bare string.

The paragraph has three parts:

1.  **Before randomisation**, there is one sentence per category, or per
    step for steps without a category. The first sentence opens “Of N
    participants assessed for eligibility”; later ones open “A further”.
    Each gives the number removed and its percentage of those entering
    that category or step. The last of these sentences ends “, leaving
    n”.
2.  **At randomisation**, one sentence gives the number randomised to
    each arm. Every sentence after that gives a count for each arm, with
    each percentage taken from that arm’s own entering count.
3.  **The final sentence** gives the size of the final cohort, its
    percentage of those assessed and, when there are arms, the number in
    each arm.

Steps and categories that removed nobody are left out.

## Where the words come from

Each step is described by its `reason`. A step with one reason gets the
reason in brackets. A category with several reasons lists them, each
with its own count:

> 21 (7.0%) were excluded: age missing (n = 15) and under 18 (n = 6).

An
[`exclude()`](https://mattmoo.github.io/cohortflow/reference/exclude.md)
step’s reason defaults to its label. An
[`include()`](https://mattmoo.github.io/cohortflow/reference/include.md)
step without a `reason` reads `not meeting "<label>"`, which is accurate
but clumsy, so give inclusion steps a `reason` written as the reason for
removal (“Under 18” rather than “Aged 18 or over”).

By default the first letter of each reason is lower-cased so that it
reads naturally mid-sentence. Reasons that start with an acronym, such
as “BMI missing”, are left alone. Set `lowercase_reasons = FALSE` to use
reasons exactly as written.

Category names group reasons into one sentence, but the category name
itself does not appear in the text. To get one sentence per step
instead, set `show_categories = FALSE`:

``` r

as_narrative(flow, show_categories = FALSE, style = "bullets")
```

- Of 300 participants assessed for eligibility, 15 (5.0%) were excluded
  (age missing).
- A further 6 (2.1%) were excluded (under 18).
- A further 26 (9.3%) were excluded (failed screening).
- A further 27 (10.7%) were excluded (did not consent), leaving 226.
- The remaining 226 were randomised to Control (n = 121) and
  Intervention (n = 105).
- After randomisation, 3 (2.5%) in Control and 5 (4.8%) in Intervention
  were excluded (withdrew consent).
- A further 11 (9.3%) in Control and 12 (12.0%) in Intervention were
  excluded (baseline incomplete).
- The final cohort comprised 195 participants (65.0% of those assessed):
  107 in Control and 88 in Intervention.

## Formatting options

`style = "bullets"` (above) puts one sentence on each line as a Markdown
list item. This is easier to edit into a draft and to compare against
the diagram. The other options change the wording or number formats, not
the structure:

| Argument | Default | Effect |
|----|----|----|
| `unit` | `"participants"` | Plural noun for what is counted, used as written |
| `assessed_label` | `"assessed for eligibility"` | Follows the starting count in the first sentence |
| `big_mark` | `","` | Thousands separator; `""` turns grouping off |
| `digits` | `1` | Decimal places for percentages |
| `count_by` | `NULL` | Count a hierarchy level (e.g. participants rather than rows); set `unit` to match |
| `drop_randomise` | `FALSE` | Ignore the [`randomise()`](https://mattmoo.github.io/cohortflow/reference/randomise.md) step and report everything pooled |

``` r

as_narrative(flow, unit = "patients", assessed_label = "screened",
             drop_randomise = TRUE)
```

Of 300 patients screened, 21 (7.0%) were excluded: age missing (n = 15)
and under 18 (n = 6). A further 26 (9.3%) were excluded (failed
screening). A further 27 (10.7%) were excluded (did not consent). A
further 8 (3.5%) were excluded (withdrew consent). A further 23 (10.6%)
were excluded (baseline incomplete), leaving 195. The final cohort
comprised 195 patients (65.0% of those assessed).

## Naming the stages

Most observational cohorts are selected in stages, such as an electronic
pre-screen, a records review and then the study criteria, and the
methods section usually names each stage and the cohort it produces.
Here is a flow with no randomisation, where the first category is the
pre-screen:

``` r

crit_obs <- cf_criteria() |>
  include(~ !is.na(age), label = "Age recorded", reason = "Age missing",
          category = "Pre-screen") |>
  include(~ age >= 18, label = "Aged 18 or over", reason = "Under 18",
          category = "Pre-screen") |>
  include(~ eligible_screen, label = "Records screen", reason = "Failed screening") |>
  include(~ !is.na(consent_date), label = "Consented", reason = "Did not consent")
flow_obs <- apply_criteria(dat, crit_obs, id = "participant_id")

as_narrative(flow_obs)
```

Of 300 participants assessed for eligibility, 21 (7.0%) were excluded:
age missing (n = 15) and under 18 (n = 6). A further 26 (9.3%) were
excluded (failed screening). A further 27 (10.7%) were excluded (did not
consent), leaving 226. The final cohort comprised 226 participants
(75.3% of those assessed).

Four arguments change the wording of the sentences before randomisation.
All four leave the randomisation and per-arm sentences unchanged.

### How many remain after each stage

`leaving = "all"` ends every sentence with “, leaving n”, where n is the
number remaining after that stage. The default `"last"` adds the clause
only to the last sentence.

``` r

as_narrative(flow_obs, leaving = "all")
```

Of 300 participants assessed for eligibility, 21 (7.0%) were excluded:
age missing (n = 15) and under 18 (n = 6), leaving 279. A further 26
(9.3%) were excluded (failed screening), leaving 253. A further 27
(10.7%) were excluded (did not consent), leaving 226. The final cohort
comprised 226 participants (75.3% of those assessed).

### Stage names

`stage_labels` is a named character vector. Each name is a category
name, or the step label for a step without a category; with
`show_categories = FALSE`, every name is a step label. The value is text
that names the stage:

- In the first sentence, it follows the opening: “Of 300 participants
  assessed for eligibility, *at electronic pre-screening*, 21 (7.0%)
  were excluded …”.
- In a later sentence, it replaces “A further” with “*At records
  screening*, a further 26 (9.3%) …”.

### What the remaining participants were

`leaving_labels` uses the same names. Its value follows the count in the
sentence’s leaving clause: “, leaving 253 *who met the screening
criteria*”. It has no effect on a sentence that has no leaving clause,
so it is usually combined with `leaving = "all"`.

### Ending on the last stage

When the last sentence already says how many remain, the closing “The
final cohort comprised …” sentence repeats it. `final_sentence = FALSE`
leaves the closing sentence off.

Putting all four together:

``` r

as_narrative(
  flow_obs,
  leaving        = "all",
  stage_labels   = c("Pre-screen"     = "at electronic pre-screening",
                     "Records screen" = "At records screening",
                     "Consented"      = "Of those approached"),
  leaving_labels = c("Records screen" = "who met the screening criteria",
                     "Consented"      = "who formed the study cohort"),
  final_sentence = FALSE
)
```

Of 300 participants assessed for eligibility, at electronic
pre-screening, 21 (7.0%) were excluded: age missing (n = 15) and under
18 (n = 6), leaving 279. At records screening, a further 26 (9.3%) were
excluded (failed screening), leaving 253 who met the screening criteria.
Of those approached, a further 27 (10.7%) were excluded (did not
consent), leaving 226 who formed the study cohort.

Labels are used exactly as you write them, so they must read correctly
where they are placed. A label for the first sentence follows a comma,
so it starts in lower case. A label for a later sentence starts the
sentence, so it starts with a capital letter. Categories and steps
without an entry keep the default wording.

There are two safeguards:

- A name that matches no category or step before randomisation, for
  example because of a typo, is ignored with a warning.
- `final_sentence = FALSE` is an error when the paragraph would then not
  end with the final count. That happens when a
  [`randomise()`](https://mattmoo.github.io/cohortflow/reference/randomise.md)
  step splits the flow into arms, because only the final sentence gives
  the final number in each arm, and when nobody was excluded. Use
  `drop_randomise = TRUE` to report a randomised flow pooled.

## Checking the numbers

Because the text is built from the attrition tibble, every count in it
can be found in
[`as_attrition_tibble()`](https://mattmoo.github.io/cohortflow/reference/as_attrition_tibble.md).
Put the bullet version next to the table or diagram when checking a
draft:

``` r

as_attrition_tibble(flow_obs)[, c("label", "n", "n_removed", "pct_removed")]
#> # A tibble: 7 × 4
#>   label                        n n_removed pct_removed
#>   <chr>                    <int>     <int>       <dbl>
#> 1 Assessed for eligibility   300        NA        NA  
#> 2 Pre-screen                 300        21         7  
#> 3 Age recorded               300        15         5  
#> 4 Aged 18 or over            285         6         2  
#> 5 Records screen             279        26         9.3
#> 6 Consented                  253        27        10.7
#> 7 Final cohort               226        NA        75.3
```

See
[`?as_narrative`](https://mattmoo.github.io/cohortflow/reference/as_narrative.md)
for the full rules, including how grouped steps and `count_by` are
reported.
