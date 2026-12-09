# JGZ outcomes -- functions used by src/jgz/03_outcomes_jgz.R and (the catchment
# section at the end) src/jgz_catchment/03_outcomes_jgz_catchment.R
#
# Each function takes the contact-moment rows of the JGZ cohort (the cm_<visit>
# files of 01c, bound together: one row per child x age in days, with `cm`,
# `leeftijd`, `sex`, `pc3`, `pc4`, `org` and the measurements) and returns one
# row per child with the outcome columns m<age>_<outcome>. Settings come
# from config/jgz.yml (data_preparation). Written for R 3.6.2 / dplyr 1.0.2
# and later (see src/jgz/jgz_helpers.R).
#
# One rule for every outcome (decided 23-10-2026): per child and age, the
# measurement closest to the nominal age (target days) among the contact
# moments listed for that age; on a tie the older measurement. When an age
# combines several items (Van Wiechen), each item gets its own closest
# measurement.
# Exception (09-12-2026, config wiechen_cumulative): Van Wiechen items can
# instead take the best score over the child's whole history up to the last
# contact at that age (cumulative_best()); see the open points in
# src/jgz/README.md.
#
# Tested in tests/testthat/test-jgz-outcomes.R (no CBS data needed).

suppressPackageStartupMessages(library(dplyr))

KEYS_JGZ <- c("RINPERSOONS", "RINPERSOON")

#' Value of `var` per child: the non-missing measurement closest to `target`
#' (days) among the rows of the contact moments `cms`.
#' @return data frame: RINPERSOONS, RINPERSOON, value, leeftijd (and the extra
#'   columns in `keep`, taken from the same row)
closest_measurement <- function(rows, var, cms, target, keep = character(0)) {
  d <- rows[rows$cm %in% cms & !is.na(rows[[var]]), c(KEYS_JGZ, "leeftijd", var, keep), drop = FALSE]
  if (is.character(d[[var]])) d <- d[d[[var]] != "", , drop = FALSE]
  d$dist <- abs(d$leeftijd - target)
  d <- d[order(d$RINPERSOONS, d$RINPERSOON, d$dist, -d$leeftijd), , drop = FALSE]
  d <- d[!duplicated(d[, KEYS_JGZ]), , drop = FALSE]
  d$dist <- NULL
  names(d)[names(d) == var] <- "value"
  rownames(d) <- NULL
  d
}

#' Cumulative value of `var` per child (Van Wiechen, 09-12-2026; Bastian,
#' 08-12-2026: "als je het eerder kan, kun je het later ook"): the best score
#' over the child's whole history up to his/her last contact in the contact
#' moments `cms`. Children without any contact in `cms` get no row; children
#' seen in `cms` but without any score up to then get no row either (so
#' "seen but no value" stays missing).
#' @param order scores from worst to best; values not in `order` are skipped
#' @return data frame: RINPERSOONS, RINPERSOON, value, leeftijd (the earliest
#'   age at which the best score was recorded), last_value (the most recent
#'   score up to the end), end_age (the last contact in `cms`)
cumulative_best <- function(rows, var, cms, order = c("-", "M", "+")) {
  # end of the history: the child's last contact (any row) in the interval
  end <- rows[rows$cm %in% cms, c(KEYS_JGZ, "leeftijd"), drop = FALSE]
  end <- end[order(end$RINPERSOONS, end$RINPERSOON, -end$leeftijd), , drop = FALSE]
  end <- end[!duplicated(end[, KEYS_JGZ]), , drop = FALSE]
  names(end)[names(end) == "leeftijd"] <- "end_age"
  d <- rows[!is.na(rows[[var]]) & rows[[var]] %in% order, c(KEYS_JGZ, "leeftijd", var), drop = FALSE]
  d <- merge(d, end, by = KEYS_JGZ)
  d <- d[d$leeftijd <= d$end_age, , drop = FALSE]
  if (nrow(d) == 0) {
    return(data.frame(RINPERSOONS = character(0), RINPERSOON = character(0), value = character(0),
                      leeftijd = numeric(0), last_value = character(0), end_age = numeric(0),
                      stringsAsFactors = FALSE))
  }
  d$rank <- match(d[[var]], order)
  # most recent score (to count children whose last score is below their best)
  last <- d[order(d$RINPERSOONS, d$RINPERSOON, -d$leeftijd), , drop = FALSE]
  last <- last[!duplicated(last[, KEYS_JGZ]), c(KEYS_JGZ, var), drop = FALSE]
  names(last)[names(last) == var] <- "last_value"
  # best score; on a tie the earliest age at which it was reached
  d <- d[order(d$RINPERSOONS, d$RINPERSOON, -d$rank, d$leeftijd), , drop = FALSE]
  d <- d[!duplicated(d[, KEYS_JGZ]), c(KEYS_JGZ, "leeftijd", var, "end_age"), drop = FALSE]
  names(d)[names(d) == var] <- "value"
  d <- merge(d, last, by = KEYS_JGZ)
  d <- d[, c(KEYS_JGZ, "value", "leeftijd", "last_value", "end_age")]
  rownames(d) <- NULL
  d
}

# Join a list of child-level tables (each with KEYS_JGZ) into one
join_children <- function(tables) {
  tables <- tables[vapply(tables, nrow, integer(1)) > 0]
  if (length(tables) == 0) return(NULL)
  Reduce(function(a, b) full_join(a, b, by = KEYS_JGZ), tables)
}


# ---- Postcode and organisation per age -------------------------------------------------

#' pc4_m<age>, pc3_m<age> and org_m<age>: from the child's row closest to the
#' nominal age among all contact moments used for that age (any outcome).
#' The map tables use pc4/pc3 of the GBA address on the contact date (01b);
#' org is the organisation of that contact (missing when two organisations
#' recorded the same child on the same day, see 01a).
age_geography <- function(rows, age_cms, target_days) {
  out <- lapply(names(age_cms), function(age) {
    d <- rows[rows$cm %in% age_cms[[age]], , drop = FALSE]
    d$any_row <- 1L
    g <- closest_measurement(d, "any_row", age_cms[[age]], target_days[[age]], keep = c("pc4", "pc3", "org"))
    g <- g[, c(KEYS_JGZ, "pc4", "pc3", "org")]
    names(g) <- c(KEYS_JGZ, paste0(c("pc4_", "pc3_", "org_"), age))
    g
  })
  join_children(out)
}


# ---- BMI ----------------------------------------------------------------------------------

#' m<age>_bmi, m<age>_bmi_p90 (BMI above the 90th percentile) and
#' m<age>_bmi_p10 (below the 10th percentile) per age.
#' Non-finite BMI (Inf / NaN, from a length of 0 in 01c) is set to missing
#' before a measurement is picked, so a child falls back to its next-closest
#' valid measurement in the window and mean/sd for the z-score stay finite.
#' Outliers (|z| > z_max, z within age x sex) are set to missing first.
#' The cut-offs are computed over all children with a BMI at that age, within
#' sex (by_sex = TRUE) or boys and girls together.
bmi_outcomes <- function(rows, ages, target_days, z_max = 5, by_sex = TRUE) {
  bad <- !is.na(rows$BMI) & !is.finite(rows$BMI)
  if (any(bad)) {
    message(sprintf("BMI: %d non-finite value(s) (Inf/NaN, length 0?) set to missing", sum(bad)))
    rows$BMI[bad] <- NA_real_
  }
  out <- lapply(names(ages), function(age) {
    d <- closest_measurement(rows, "BMI", ages[[age]], target_days[[age]], keep = "sex")
    if (nrow(d) == 0) return(d[, KEYS_JGZ])
    d <- d %>%
      group_by(sex) %>%
      mutate(z = (value - mean(value)) / sd(value)) %>%
      ungroup() %>%
      mutate(value = ifelse(!is.na(z) & abs(z) > z_max, NA_real_, value))
    n_out <- sum(is.na(d$value))
    if (n_out > 0) message(sprintf("BMI %s: %d outlier(s) (|z| > %s) set to missing", age, n_out, z_max))
    grp <- if (isTRUE(by_sex)) d$sex else rep("all", nrow(d))
    p90 <- ave(d$value, grp, FUN = function(x) stats::quantile(x, 0.9, na.rm = TRUE))
    p10 <- ave(d$value, grp, FUN = function(x) stats::quantile(x, 0.1, na.rm = TRUE))
    res <- data.frame(d[, KEYS_JGZ],
                      bmi = d$value,
                      bmi_p90 = as.integer(d$value > p90),
                      bmi_p10 = as.integer(d$value < p10),
                      stringsAsFactors = FALSE)
    names(res)[-(1:2)] <- paste0(age, "_", c("bmi", "bmi_p90", "bmi_p10"))
    res
  })
  join_children(out)
}


# ---- Van Wiechen language items -------------------------------------------------------------

#' The raw health file codes the items as numbers (1 = +, 2 = -, 3 = M); older
#' panels hold the text "+", "-", "M". Anything else (e.g. ".r", the marker of
#' a removed conflict) becomes missing. Same coding as the map tables.
wiechen_code <- function(x) {
  x <- trimws(as.character(haven::zap_labels(x)))
  unname(c("1" = "+", "2" = "-", "3" = "M", "+" = "+", "-" = "-", "M" = "M")[x])
}

#' Per age and item: m<age>_<item>_can (+ or M) and m<age>_<item>_notseen
#' (- or M); for items in `no_m`: m<age>_<item> (+). Plus
#' m<age>_language_delay = at least one of the core items of that age scored
#' - (M, reported only by the parent, is not a delay).
#' @param items named list per age: outcome name -> raw variable, e.g.
#'   list(m024 = list(words2 = "zin2w", bodyparts = "pop6"))
#' @param delay_items named list per age: the core items (outcome names) that
#'   define language_delay; NULL = all items of that age
#' @param delay_complete TRUE: language_delay only for children with ALL core
#'   items of that age scored (missing otherwise), so every child is judged on
#'   the same items (decided 11-11-2026); FALSE: for children with at least one
#'   core item scored
#' @param cumulative FALSE: per item the score closest to the nominal age
#'   (closest_measurement()); TRUE: per item the best score (+ > M > -) over
#'   the whole history up to the child's last contact at that age
#'   (cumulative_best(); 09-12-2026). `rows` must then also hold the earlier
#'   contact moments. language_delay then means: a core item never scored + or
#'   M up to that contact.
wiechen_outcomes <- function(rows, ages, items, target_days, no_m = character(0),
                             delay_items = NULL, delay_complete = FALSE, cumulative = FALSE) {
  out <- lapply(names(ages), function(age) {
    per_item <- lapply(names(items[[age]]), function(item) {
      var <- items[[age]][[item]]
      if (!var %in% names(rows)) stop("Van Wiechen variable ", var, " not in the contact-moment files")
      r <- rows[, c(KEYS_JGZ, "cm", "leeftijd")]
      r$code <- wiechen_code(rows[[var]])
      if (isTRUE(cumulative)) {
        d <- cumulative_best(r, "code", ages[[age]])
        n_down <- sum(match(d$last_value, c("-", "M", "+")) < match(d$value, c("-", "M", "+")))
        message(sprintf("Van Wiechen %s_%s (cumulative): %d children, %d of them with a later score below their best",
                        age, item, nrow(d), n_down))
      } else {
        d <- closest_measurement(r, "code", ages[[age]], target_days[[age]])
      }
      res <- d[, KEYS_JGZ]
      if (item %in% no_m) {
        res[[paste0(age, "_", item)]] <- as.integer(d$value == "+")
      } else {
        res[[paste0(age, "_", item, "_can")]]     <- as.integer(d$value %in% c("+", "M"))
        res[[paste0(age, "_", item, "_notseen")]] <- as.integer(d$value %in% c("-", "M"))
      }
      res[[paste0(".min_", item)]] <- as.integer(d$value == "-")
      res
    })
    res <- join_children(per_item)
    if (is.null(res)) return(data.frame(RINPERSOONS = character(0), RINPERSOON = character(0)))
    min_cols <- grep("^\\.min_", names(res), value = TRUE)
    core <- if (is.null(delay_items[[age]])) names(items[[age]]) else unlist(delay_items[[age]])
    if (!all(core %in% names(items[[age]]))) {
      stop("language_delay items for ", age, " not in wiechen_items: ",
           paste(setdiff(core, names(items[[age]])), collapse = ", "))
    }
    m <- as.matrix(res[, paste0(".min_", core), drop = FALSE])
    n_scored <- rowSums(!is.na(m))
    enough <- if (isTRUE(delay_complete)) n_scored == length(core) else n_scored > 0
    res[[paste0(age, "_language_delay")]] <-
      ifelse(enough, as.integer(rowSums(m == 1, na.rm = TRUE) > 0), NA_integer_)
    res[, setdiff(names(res), min_cols)]
  })
  join_children(out)
}


# ---- SDQ ----------------------------------------------------------------------------------------

#' m<age>_sdq<cutoff> = SDQ total score >= cutoff; for the ages in
#' `score_ages` also m<age>_sdq = the total score itself (same measurement),
#' for means. Scores above `max_score` (impossible; the range is 0-40) are
#' treated as missing before choosing the measurement.
sdq_outcomes <- function(rows, ages, target_days, cutoff = 11, max_score = 40,
                         score_ages = character(0)) {
  r <- rows[, c(KEYS_JGZ, "cm", "leeftijd")]
  r$sdq <- suppressWarnings(as.numeric(as.character(haven::zap_labels(rows$sdq_t))))
  n_bad <- sum(!is.na(r$sdq) & (r$sdq < 0 | r$sdq > max_score))
  if (n_bad > 0) message(sprintf("SDQ: %d score(s) outside 0-%s set to missing", n_bad, max_score))
  r$sdq[!is.na(r$sdq) & (r$sdq < 0 | r$sdq > max_score)] <- NA
  out <- lapply(names(ages), function(age) {
    d <- closest_measurement(r, "sdq", ages[[age]], target_days[[age]])
    res <- d[, KEYS_JGZ]
    res[[paste0(age, "_sdq", cutoff)]] <- as.integer(d$value >= cutoff)
    if (age %in% score_ages) res[[paste0(age, "_sdq")]] <- d$value
    res
  })
  join_children(out)
}


# ---- Visus ---------------------------------------------------------------------------------------

#' m<age>_visus = 1 when the conclusion of the vision test (visus_c) is in
#' `abnormal`, 0 when it is in `normal`, missing otherwise. Codes are compared
#' as lower-case text, so both the code ("3") and the label ("onvoldoende") work.
visus_outcomes <- function(rows, ages, target_days, abnormal = c("3", "onvoldoende"),
                           normal = c("1", "voldoende")) {
  r <- rows[, c(KEYS_JGZ, "cm", "leeftijd")]
  v <- tolower(trimws(as.character(haven::zap_labels(rows$visus_c))))
  r$visus <- ifelse(v %in% tolower(abnormal), 1L, ifelse(v %in% tolower(normal), 0L, NA_integer_))
  out <- lapply(names(ages), function(age) {
    d <- closest_measurement(r, "visus", ages[[age]], target_days[[age]])
    res <- d[, KEYS_JGZ]
    res[[paste0(age, "_visus")]] <- d$value
    res
  })
  join_children(out)
}


# ---- Catchment sample: bereik (take-up) --------------------------------------------------
# Used by src/jgz_catchment/03_outcomes_jgz_catchment.R. Since 27-11-2026
# bereik is an outcome of the JGZ kaart and kloof like every other JGZ
# outcome, so the catchment cohort file has the same columns: outcomes
# m<age>_takeup*, area columns org_/pc4_/pc3_<age> and the predictors of step 02.

#' Take-up outcomes from the "observed" flags of the catchment sample (step 01):
#' m<age>_takeup = seen at that contact moment, plus <last age>_takeup_always
#' (seen at all) and <last age>_takeup_any (seen at least once), all with the
#' same denominator (27-10-2026).
#' @param catch       catchment sample, with d_observed_<moment> columns
#' @param takeup_ages named list age -> contact moment, e.g. list(m024 = "2y")
takeup_outcomes <- function(catch, takeup_ages) {
  for (age in names(takeup_ages)) {
    src_col <- paste0("d_observed_", takeup_ages[[age]])
    if (!src_col %in% names(catch)) stop(src_col, " not in the catchment sample")
    catch[[paste0(age, "_takeup")]] <- as.integer(haven::zap_labels(catch[[src_col]]))
  }
  take_cols <- paste0(names(takeup_ages), "_takeup")
  n_seen <- rowSums(as.matrix(as.data.frame(catch)[, take_cols, drop = FALSE]))
  last_age <- utils::tail(names(takeup_ages), 1)
  catch[[paste0(last_age, "_takeup_always")]] <- as.integer(n_seen == length(take_cols))
  catch[[paste0(last_age, "_takeup_any")]]    <- as.integer(n_seen > 0)
  catch
}

#' Organisation code (6, 7, 10, 12) of the catchment area. The R rebuild of the
#' catchment sample stores the organisation codes; Coen's Stata file numbered the
#' areas 1-4. Both are accepted; `org_codes` is the vector of codes in area order
#' (ORG_CODES in src/jgz/jgz_helpers.R).
catchment_org <- function(x, org_codes) {
  raw <- as.numeric(haven::zap_labels(x))
  vals <- unique(raw[!is.na(raw)])
  if (all(vals %in% org_codes)) return(raw)
  if (all(vals %in% seq_along(org_codes))) return(unname(org_codes[raw]))
  stop("org_catchment has values that are neither organisation codes (", paste(org_codes, collapse = ", "),
       ") nor area numbers 1-", length(org_codes), ": ", paste(sort(vals), collapse = ", "))
}

#' Area columns per take-up age, named as in the JGZ cohort (org_<age>,
#' pc4_<age>, pc3_<age>), so the kaart and kloof treat the take-up outcomes like
#' the other outcomes. Bereik is about where the child lives (27-10-2026): org =
#' the catchment area (the child lived there during all three windows), pc4 =
#' the child's address at the reference age of step 01 (postcode_4, 36 months,
#' as Coen), the same for every age, so every take-up outcome has the same
#' denominator per area.
catchment_geography <- function(catch, ages, org_codes) {
  org <- catchment_org(catch$org_catchment, org_codes)
  pc4 <- as.integer(haven::zap_labels(catch$postcode_4))
  out <- as.data.frame(catch)[, KEYS_JGZ, drop = FALSE]
  for (age in ages) {
    out[[paste0("org_", age)]] <- org
    out[[paste0("pc4_", age)]] <- pc4
    out[[paste0("pc3_", age)]] <- pc4 %/% 10L
  }
  out
}

#' Join the predictors of step 02 onto ALL children (left join). Step 02 drops
#' children without a parental income at any age or without a household type,
#' and 01b those without a known mother; for an outcome with a fixed denominator
#' such as bereik those children must stay in the file, with missing predictors.
#' Only the columns step 02 added are taken (`input_cols` = the columns of its
#' input, 01_cohort.rds).
join_predictors <- function(children, predictors, input_cols) {
  new_cols <- setdiff(names(predictors), c(input_cols, names(children)))
  if (length(new_cols) == 0) stop("join_predictors: no predictor columns to add")
  pred <- as.data.frame(predictors)[, c(KEYS_JGZ, new_cols), drop = FALSE]
  if (anyDuplicated(pred[, KEYS_JGZ])) stop("join_predictors: duplicate children in the predictors")
  left_join(children, pred, by = KEYS_JGZ)
}
