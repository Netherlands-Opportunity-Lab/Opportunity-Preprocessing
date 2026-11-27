# =============================================================================
# JGZ catchment sample -- 03. Bereik (take-up) outcomes
#
# Turns the catchment sample of 01 (Coen's dataset, one row per child living
# in an organisation's catchment area at 2y, 3y and 3y9m) into a cohort file
# with the bereik outcomes under the JGZ names (27-10-2026: per contact moment,
# plus "always" and "at least once", all with the same denominator):
#
#   m024_takeup, m036_takeup, m045_takeup   seen by the JGZ at 2y / 3y / 3y9m
#   m045_takeup_always                        seen at all three
#   m045_takeup_any                           seen at least once
#
# "Seen" = any JGZ panel row in the contact-moment window, by any organisation
# (setting catch_observed_same_org). Bereik is about where the child lives
# (org_catchment, postcode_4), not which organisation saw the child. Areas
# without JGZ data (takeup_exclude: Verian's Apeldoorn) are left out.
#
# Since 27-11-2026 bereik is an outcome of the JGZ kaart and kloof (Bastian,
# 20-11-2026), so the cohort file has the same columns as the JGZ cohort file:
#   org_<age>, pc4_<age>, pc3_<age>  catchment area and the child's PC4 (address
#                                    at 36 months), the same for every age
#   sex                              Men / Women
#   the predictors of step 02        income_parents(_perc)_<age>, wealth,
#                                    migration background, household type,
#                                    parents' education (income groups: step 04)
# Every child of the catchment sample stays in the file; children that 01b or
# 02 dropped (no known mother, no parental income at any age, no household
# type) have missing predictors. The analysis leaves a child out of an outcome
# when it has no parental income at that age, as for every JGZ outcome.
# Functions: src/lib/P_2_1_jgz_outcomes.R (catchment section).
#
#   Input : the .rds copy of loc$catch_sample_file (output of 01),
#           temp/jgz_catchment/01_cohort.rds (01b), temp/jgz_catchment/02_predictors.rds (02)
#   Output: temp/jgz_catchment/03_outcomes.rds, temp/jgz_catchment/03_sample_size.rds
#           (step 04, src/jgz/04_postprocessing_jgz.R, writes output/jgz_catchment_cohort.rds)
#
# Run from the repository root.
# =============================================================================

jgz_config_file <- if (exists("run_config_file")) run_config_file else "config/jgz_catchment.yml"
source("src/jgz/jgz_helpers.R")
source(list.files("src/lib", "jgz_outcomes\\.R$", full.names = TRUE))

catch <- readRDS(sub("\\.dta$", ".rds", loc$catch_sample_file))

cohort_dat <- catch %>%
  mutate(RINPERSOONS = as_chr(rinpersoons), RINPERSOON = as_chr(rinpersoon)) %>%
  select(RINPERSOONS, RINPERSOON, everything(), -rinpersoons, -rinpersoon)

# Leave out areas that are in an organisation's catchment list but not in its
# JGZ data (cfg$takeup_exclude; Verian's Apeldoorn), as Coen's regression
# do-file does. Otherwise every child there counts as "not seen": in the RA
# run of 18-11-2026 Verian's take-up was ~46%, with Apeldoorn PC4s at 0.00-0.02
# and the rest of Verian's area at 0.75-1.00. Coen's .dta (step 01) keeps
# these children, because his do-file drops them itself.
n_before <- nrow(cohort_dat)
for (ex in cfg$takeup_exclude) {
  if (!"gemeente" %in% names(cohort_dat)) stop("gemeente not in the catchment sample: cannot apply takeup_exclude")
  drop <- as.numeric(haven::zap_labels(cohort_dat$org_catchment)) %in% ex$org &
    cohort_dat$gemeente %in% unlist(ex$gemeente)
  message(sprintf("takeup_exclude: %d children of org %s in %s left out", sum(drop), ex$org,
                  paste(unlist(ex$gemeente), collapse = ", ")))
  cohort_dat <- cohort_dat[!drop, , drop = FALSE]
}


# ---- Outcomes ----------------------------------------------------------------------------
cohort_dat <- takeup_outcomes(cohort_dat, cfg$takeup_ages)
last_age <- utils::tail(names(cfg$takeup_ages), 1)
# same definition as Coen's d_observed_3cms (ever seen) -- a check, not a choice
stopifnot(all(cohort_dat[[paste0(last_age, "_takeup_any")]] ==
                as.integer(haven::zap_labels(cohort_dat$d_observed_3cms)), na.rm = TRUE))


# ---- Area columns per age and sex (as in the JGZ cohort file) ------------------------------
geography <- catchment_geography(cohort_dat, names(cfg$takeup_ages), ORG_CODES)
cohort_dat <- cohort_dat %>%
  left_join(geography, by = c("RINPERSOONS", "RINPERSOON")) %>%
  mutate(sex = jgz_sex(gbageslacht))
message(sprintf("Children without a PC4 (address at the reference age): %d; without sex: %d",
                sum(is.na(cohort_dat$postcode_4)), sum(is.na(cohort_dat$sex))))


# ---- Predictors of step 02 (left join: every child stays) -----------------------------------
input_cols  <- names(readRDS(file.path(loc$temp_folder, "01_cohort.rds")))
predictors  <- readRDS(file.path(loc$temp_folder, "02_predictors.rds"))
cohort_dat  <- join_predictors(cohort_dat, predictors, input_cols)
rm(predictors)
check_keys_jgz(cohort_dat, c("RINPERSOONS", "RINPERSOON"), "catchment outcomes")


# ---- Overview: take-up and how many children have a parental income at that age ----------
y_cols <- grep("^m[0-9]{3}_", names(cohort_dat), value = TRUE)
overview <- data.frame(
  outcome  = y_cols,
  children = vapply(y_cols, function(v) sum(!is.na(cohort_dat[[v]])), numeric(1)),
  mean     = vapply(y_cols, function(v) round(mean(cohort_dat[[v]], na.rm = TRUE), 3), numeric(1)),
  with_income = vapply(y_cols, function(v) {
    inc <- paste0("income_parents_perc_", sub("_.*$", "", v))
    if (inc %in% names(cohort_dat)) sum(!is.na(cohort_dat[[v]]) & !is.na(cohort_dat[[inc]])) else NA_real_
  }, numeric(1)),
  row.names = NULL)
print(overview, row.names = FALSE)
write.csv(overview, file.path(loc$temp_folder, "03_outcome_overview.csv"), row.names = FALSE)
# Take-up among children with and without a parental income at that age: the
# kaart and kloof only use the first group, so a difference here is selection
inc_first <- paste0("income_parents_perc_", names(cfg$takeup_ages)[1])
if (inc_first %in% names(cohort_dat)) {
  message("Take-up by whether the child has a parental income (", inc_first, "):")
  print(round(sapply(split(as.data.frame(cohort_dat)[, y_cols, drop = FALSE],
                           ifelse(is.na(cohort_dat[[inc_first]]), "no income", "income")),
                     colMeans, na.rm = TRUE), 3))
}
print(table(org_catchment = cohort_dat$org_catchment, useNA = "ifany"))


# ---- Write --------------------------------------------------------------------------------------
sample_size <- tibble::tibble(n_1_catchment_sample = n_before, n_2_after_takeup_exclude = nrow(cohort_dat),
                              n_3_with_predictors = sum(!is.na(cohort_dat$migration_background)))
saveRDS(cohort_dat,  file.path(loc$temp_folder, "03_outcomes.rds"))
saveRDS(sample_size, file.path(loc$temp_folder, "03_sample_size.rds"))
