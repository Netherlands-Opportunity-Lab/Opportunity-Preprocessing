# JGZ outcomes (src/lib/P_2_1_jgz_outcomes.R), used by src/jgz/03_outcomes_jgz.R.
# Toy contact-moment rows, no CBS data needed.
root <- file.path("..", "..")
suppressPackageStartupMessages(library(dplyr))
source(file.path(root, "src", "lib", "P_2_1_jgz_outcomes.R"))

target <- list(m024 = 730, m036 = 1095, m045 = 1368, m060 = 2190)

# one row per child x age in days, as the cm_<visit> files of 01c
row <- function(rin, cm, leeftijd, ...) {
  data.frame(RINPERSOONS = "R", RINPERSOON = rin, cm = cm, leeftijd = leeftijd,
             sex = "boy", pc3 = 101, pc4 = 1011, org = 7, ..., stringsAsFactors = FALSE)
}

test_that("closest_measurement takes the non-missing value closest to the nominal age", {
  rows <- bind_rows(
    row("a", "18months", 560, BMI = 16),
    row("a", "2years", 700, BMI = 17),
    row("a", "2years", 770, BMI = 18),        # 40 days off: 700 is 30 days off
    row("b", "2years", 760, BMI = NA),        # missing value is skipped
    row("b", "18months", 600, BMI = 15),
    row("c", "2years", 700, BMI = 20),
    row("c", "2years", 760, BMI = 21))        # tie (30 days): the older one
  out <- closest_measurement(rows, "BMI", c("18months", "2years"), 730)
  expect_equal(out$value[out$RINPERSOON == "a"], 17)
  expect_equal(out$value[out$RINPERSOON == "b"], 15)
  expect_equal(out$value[out$RINPERSOON == "c"], 21)
  # only the listed contact moments
  out2 <- closest_measurement(rows, "BMI", "2years", 730)
  expect_false("b" %in% out2$RINPERSOON)
})

test_that("bmi_outcomes: p90/p10 flags over all children at that age, outliers dropped", {
  set.seed(1)
  rows <- row(paste0("k", 1:200), "2years", 730, BMI = c(seq(14, 19, length.out = 199), 60))
  rows$sex <- rep(c("boy", "girl"), 100)
  out <- bmi_outcomes(rows, list(m024 = "2years"), target, z_max = 5, by_sex = FALSE)
  expect_true(all(c("m024_bmi", "m024_bmi_p90", "m024_bmi_p10") %in% names(out)))
  expect_true(is.na(out$m024_bmi[out$RINPERSOON == "k200"]))        # the 60 is an outlier
  expect_equal(mean(out$m024_bmi_p90, na.rm = TRUE), 0.1, tolerance = 0.01)
  expect_equal(mean(out$m024_bmi_p10, na.rm = TRUE), 0.1, tolerance = 0.01)
  by_sex <- bmi_outcomes(rows, list(m024 = "2years"), target, by_sex = TRUE)
  expect_equal(nrow(by_sex), 200)
})

test_that("bmi_outcomes: Inf/NaN BMI is dropped before picking, child falls back to a valid one", {
  rows <- row(paste0("k", 1:100), "2years", 735, BMI = seq(14, 19, length.out = 100))
  rows <- bind_rows(rows,
                    row("k1", "2years", 730, BMI = Inf),   # closer to 730 than the valid 14, but invalid
                    row("k2", "2years", 730, BMI = NaN))
  rows$sex <- ifelse(rows$RINPERSOON %in% paste0("k", seq(1, 100, 2)), "boy", "girl")
  out <- suppressMessages(bmi_outcomes(rows, list(m024 = "2years"), target, by_sex = TRUE))
  expect_true(all(is.finite(out$m024_bmi)))
  expect_equal(out$m024_bmi[out$RINPERSOON == "k1"], 14)
  expect_false(is.na(out$m024_bmi[out$RINPERSOON == "k2"]))
})

test_that("wiechen_outcomes: _can = + or M, _notseen = - or M, no-M items, language delay", {
  rows <- bind_rows(
    row("a", "2years", 730, zin2w = "1", pop6 = "3"),   # + and M
    row("b", "2years", 730, zin2w = "2", pop6 = "1"),   # - and +
    row("c", "18months", 550, zin2w = NA, pop6 = "2"),  # only pop6 (-), at 18 months
    row("d", "2years", 730, zin2w = ".r", pop6 = NA),   # removed conflict: missing
    row("e", "3years9m", 1368, zin2w = NA, pop6 = NA, verstaan2 = "1", vragen1 = "3"))
  out <- wiechen_outcomes(rows,
                          ages = list(m024 = c("18months", "2years"), m045 = c("3years", "3years9m")),
                          items = list(m024 = list(words2 = "zin2w", bodyparts = "pop6"),
                                       m045 = list(questions = "vragen1", intelligible = "verstaan2")),
                          target_days = target, no_m = "intelligible")
  get <- function(rin, col) out[[col]][out$RINPERSOON == rin]
  expect_equal(get("a", "m024_words2_can"), 1L);     expect_equal(get("a", "m024_words2_notseen"), 0L)
  expect_equal(get("a", "m024_bodyparts_can"), 1L);  expect_equal(get("a", "m024_bodyparts_notseen"), 1L)
  expect_equal(get("b", "m024_words2_can"), 0L);     expect_equal(get("b", "m024_language_delay"), 1L)
  expect_equal(get("a", "m024_language_delay"), 0L)
  expect_true(is.na(get("c", "m024_words2_can")));   expect_equal(get("c", "m024_language_delay"), 1L)
  expect_false("d" %in% out$RINPERSOON)               # no valid item at all
  expect_equal(get("e", "m045_intelligible"), 1L)
  expect_false("m045_intelligible_can" %in% names(out))
  expect_equal(get("e", "m045_questions_can"), 1L);  expect_equal(get("e", "m045_questions_notseen"), 1L)
})

test_that("cumulative_best: best score up to the last contact in the interval", {
  rows <- bind_rows(
    row("a", "18months", 550, code = "+"),
    row("a", "2years", 730, code = "-"),      # later -, best stays + (reached at 550)
    row("b", "14months", 420, code = "M"),    # history before the interval counts
    row("b", "2years", 740, code = NA),       # seen at 2y without a score
    row("c", "2years", 700, code = "-"),
    row("c", "3years", 1100, code = "+"),     # after the interval: not used
    row("d", "14months", 420, code = "+"),    # not seen in the interval: no value
    row("e", "2years", 730, code = NA))       # seen, never scored: missing
  out <- cumulative_best(rows, "code", c("18months", "2years"))
  get <- function(rin, col) out[[col]][out$RINPERSOON == rin]
  expect_equal(get("a", "value"), "+"); expect_equal(get("a", "leeftijd"), 550)
  expect_equal(get("a", "last_value"), "-"); expect_equal(get("a", "end_age"), 730)
  expect_equal(get("b", "value"), "M")
  expect_equal(get("c", "value"), "-")
  expect_false(any(c("d", "e") %in% out$RINPERSOON))
})

test_that("wiechen_outcomes with cumulative = TRUE", {
  rows <- bind_rows(
    row("a", "18months", 550, zin2w = "1", pop6 = "2"),
    row("a", "2years", 730, zin2w = "2", pop6 = "1"),   # words2: + earlier; bodyparts: + now
    row("b", "14months", 420, zin2w = "3", pop6 = "2"),
    row("b", "2years", 730, zin2w = NA, pop6 = "2"))    # words2 M from 14 months; bodyparts never +
  args <- list(rows = rows, ages = list(m024 = c("18months", "2years")),
               items = list(m024 = list(words2 = "zin2w", bodyparts = "pop6")),
               target_days = target, delay_complete = TRUE)
  cum <- suppressMessages(do.call(wiechen_outcomes, c(args, cumulative = TRUE)))
  get <- function(out, rin, col) out[[col]][out$RINPERSOON == rin]
  expect_equal(get(cum, "a", "m024_words2_can"), 1L);  expect_equal(get(cum, "a", "m024_words2_notseen"), 0L)
  expect_equal(get(cum, "a", "m024_language_delay"), 0L)
  expect_equal(get(cum, "b", "m024_words2_can"), 1L);  expect_equal(get(cum, "b", "m024_words2_notseen"), 1L)
  expect_equal(get(cum, "b", "m024_language_delay"), 1L)
  closest <- do.call(wiechen_outcomes, c(args, cumulative = FALSE))
  expect_equal(get(closest, "a", "m024_words2_can"), 0L)   # closest to 730 is the - at 730
  expect_true(is.na(get(closest, "b", "m024_words2_can")))   # 14 months is outside the interval
})

test_that("language_delay: only core items, and only when all core items are scored", {
  rows <- bind_rows(
    row("a", "2years", 730, zin2w = "1", pop6 = "1", noemt = "2"),   # extra item -: not core
    row("b", "2years", 730, zin2w = "2", pop6 = "1", noemt = "1"),   # core item -
    row("c", "2years", 730, zin2w = "2", pop6 = NA,  noemt = "1"),   # core item missing
    row("d", "2years", 730, zin2w = "3", pop6 = "1", noemt = "1"))   # M is not a delay
  args <- list(rows = rows, ages = list(m024 = "2years"),
               items = list(m024 = list(words2 = "zin2w", bodyparts = "pop6", me_i = "noemt")),
               target_days = target, delay_items = list(m024 = c("words2", "bodyparts")))
  complete <- do.call(wiechen_outcomes, c(args, delay_complete = TRUE))
  get <- function(out, rin) out$m024_language_delay[out$RINPERSOON == rin]
  expect_equal(get(complete, "a"), 0L)
  expect_equal(get(complete, "b"), 1L)
  expect_true(is.na(get(complete, "c")))
  expect_equal(get(complete, "d"), 0L)
  any_scored <- do.call(wiechen_outcomes, c(args, delay_complete = FALSE))
  expect_equal(get(any_scored, "c"), 1L)
  expect_error(wiechen_outcomes(rows, list(m024 = "2years"), list(m024 = list(words2 = "zin2w")), target,
                                delay_items = list(m024 = "nope")), "not in wiechen_items")
})

test_that("sdq_outcomes: score >= cut-off, impossible scores dropped", {
  rows <- bind_rows(row("a", "groep2", 2190, sdq_t = 11), row("b", "groep2", 2190, sdq_t = 10),
                    row("c", "groep2", 2190, sdq_t = 117), row("c", "groep2", 2300, sdq_t = 12))
  out <- sdq_outcomes(rows, list(m060 = "groep2"), target, cutoff = 11, max_score = 40)
  expect_equal(out$m060_sdq11[order(out$RINPERSOON)], c(1L, 0L, 1L))   # c: 117 ignored, 12 used
  expect_false("m060_sdq" %in% names(out))
  with_score <- sdq_outcomes(rows, list(m060 = "groep2"), target, score_ages = "m060")
  expect_equal(with_score$m060_sdq[order(with_score$RINPERSOON)], c(11, 10, 12))
})

test_that("visus_outcomes: codes and labels, unknown values missing", {
  rows <- bind_rows(row("a", "3years", 1095, visus_c = "3"), row("b", "3years", 1095, visus_c = "voldoende"),
                    row("c", "3years", 1095, visus_c = "2"), row("d", "3years", 1095, visus_c = "9"))
  out <- visus_outcomes(rows, list(m036 = "3years"), target,
                        abnormal = c("3", "onvoldoende"), normal = c("1", "2", "voldoende", "twijfelachtig"))
  expect_equal(out$m036_visus[order(out$RINPERSOON)], c(1L, 0L, 0L))
  expect_false("d" %in% out$RINPERSOON)
})

test_that("age_geography: postcode and organisation of the contact closest to the nominal age", {
  rows <- bind_rows(row("a", "18months", 550), row("a", "2years", 740))
  rows$pc4 <- c(1011, 2022); rows$org <- c(6, 7)
  out <- age_geography(rows, list(m024 = c("18months", "2years")), target)
  expect_equal(out$pc4_m024, 2022); expect_equal(out$org_m024, 7)
})

test_that("config/jgz.yml lists outcomes the functions can make", {
  cfg <- config::get("data_preparation", file = file.path(root, "config", "jgz.yml"))
  ages <- unique(c(names(cfg$bmi_ages), names(cfg$wiechen_ages), names(cfg$sdq_ages), names(cfg$visus_ages)))
  expect_true(all(ages %in% names(cfg$outcome_target_days)))
  expect_setequal(names(cfg$wiechen_items), names(cfg$wiechen_ages))
  for (a in names(cfg$language_delay_items)) {
    expect_true(all(unlist(cfg$language_delay_items[[a]]) %in% names(cfg$wiechen_items[[a]])), info = a)
  }
  checks <- config::get(file = file.path(root, "config", "jgz.yml"))$final_checks
  y_expected <- grep("^y_", checks$expected_columns, value = TRUE)
  made <- c(as.vector(outer(names(cfg$bmi_ages), c("bmi", "bmi_p90", "bmi_p10"), function(a, o) paste0("y_", a, "_", o))),
            unlist(lapply(names(cfg$wiechen_items), function(a) {
              its <- names(cfg$wiechen_items[[a]])
              c(paste0("y_", a, "_language_delay"),
                unlist(lapply(its, function(i) if (i %in% unlist(cfg$wiechen_no_m)) paste0("y_", a, "_", i)
                              else paste0("y_", a, "_", i, c("_can", "_notseen")))))
            })),
            paste0("y_", names(cfg$sdq_ages), "_sdq", cfg$sdq_cutoff),
            paste0("y_", unlist(cfg$sdq_score_ages), "_sdq"),
            paste0("y_", names(cfg$visus_ages), "_visus"))
  expect_true(all(y_expected %in% made), info = paste(setdiff(y_expected, made), collapse = ", "))
})


# ---- Catchment sample (bereik) -----------------------------------------------------------

catch_toy <- data.frame(
  RINPERSOONS = "R", RINPERSOON = c("a", "b", "c", "d"),
  d_observed_2y = c(1, 0, 1, 0), d_observed_3y = c(1, 1, 0, 0), d_observed_3y9m = c(1, 1, 1, 0),
  org_catchment = c(6, 7, 10, 12), postcode_4 = c(5911, 7701, 8181, 1234),
  stringsAsFactors = FALSE)
ages_toy <- list(m024 = "2y", m036 = "3y", m045 = "3y9m")
org_codes_toy <- c(LimburgNoord = 6, ZONL = 7, Verian = 10, org12 = 12)

test_that("takeup_outcomes makes the take-up per moment, always and any, with the same denominator", {
  out <- takeup_outcomes(catch_toy, ages_toy)
  expect_equal(out$m024_takeup, c(1L, 0L, 1L, 0L))
  expect_equal(out$m036_takeup, c(1L, 1L, 0L, 0L))
  expect_equal(out$m045_takeup_always, c(1L, 0L, 0L, 0L))
  expect_equal(out$m045_takeup_any, c(1L, 1L, 1L, 0L))
  expect_error(takeup_outcomes(catch_toy, list(m024 = "5y")), "d_observed_5y")
})

test_that("catchment_org keeps organisation codes and maps Coen's area numbers 1-4", {
  expect_equal(catchment_org(c(6, 7, 10, 12, NA), org_codes_toy), c(6, 7, 10, 12, NA))
  expect_equal(catchment_org(c(1, 2, 3, 4), org_codes_toy), c(6, 7, 10, 12))
  expect_error(catchment_org(c(6, 55), org_codes_toy), "neither")
})

test_that("catchment_geography gives org_/pc4_/pc3_<age>, the same for every age", {
  g <- catchment_geography(catch_toy, names(ages_toy), org_codes_toy)
  expect_named(g, c("RINPERSOONS", "RINPERSOON", "org_m024", "pc4_m024", "pc3_m024",
                    "org_m036", "pc4_m036", "pc3_m036", "org_m045", "pc4_m045", "pc3_m045"))
  expect_equal(g$org_m024, c(6, 7, 10, 12))
  expect_equal(g$pc4_m045, c(5911L, 7701L, 8181L, 1234L))
  expect_equal(g$pc3_m036, c(591L, 770L, 818L, 123L))
})

test_that("join_predictors keeps every child and adds only the predictor columns", {
  input <- data.frame(RINPERSOONS = "R", RINPERSOON = c("a", "b", "c"), birthdate = as.Date("2010-01-01"),
                      stringsAsFactors = FALSE)
  # step 02 dropped child c (no income) and d was never in its input (no mother)
  pred <- data.frame(input[1:2, ], income_parents_perc_m024 = c(0.2, 0.7), migration_background = "x",
                     stringsAsFactors = FALSE)
  out <- join_predictors(takeup_outcomes(catch_toy, ages_toy), pred, names(input))
  expect_equal(nrow(out), 4)
  expect_equal(out$income_parents_perc_m024, c(0.2, 0.7, NA, NA))
  expect_false("birthdate" %in% names(out))
  expect_error(join_predictors(catch_toy, input, names(input)), "no predictor columns")
  expect_error(join_predictors(catch_toy, rbind(pred, pred), names(input)), "duplicate")
})
