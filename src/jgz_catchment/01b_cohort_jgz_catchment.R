# =============================================================================
# JGZ catchment sample -- 01b. Cohort file for the predictor step
#
# Since 27-11-2026 bereik (take-up) is an outcome of the JGZ kaart and kloof
# (Bastian, 20-11-2026: "bereik als dummy-uitkomst, bijv. lage versus hoge
# inkomens"), so the catchment sample needs the same predictors as the JGZ
# cohort: parental income per outcome age, wealth, migration background,
# household type and parents' education. Those come from the shared predictor
# step (src/newborns/02_predictors_newborns), which reads temp/<cohort>/01_cohort.rds.
# This script writes that file for the catchment children, with the same
# columns as src/jgz/01d_cohort_jgz.R writes for the JGZ cohort:
# birth date, origin and generation as GBA labels (mother's origin when the
# child has none) and the mother as CBKSoortNr_Moeder / Rinpersoon_Moeder.
#
# As in 01d, only children with a known mother who is not a "G" person go on
# to the predictor step. That does NOT change the bereik denominator: step 03
# joins the predictors onto every child of the catchment sample, so children
# without them stay in the cohort file with missing predictors (and are left
# out of an outcome only in the analysis, as for every JGZ outcome).
#
#   Input : the .rds copy of loc$catch_sample_file (output of 01), GBAPERSOONTAB
#   Output: temp/jgz_catchment/01_cohort.rds, temp/jgz_catchment/01_sample_size.rds
#
# Run from the repository root.
# =============================================================================

jgz_config_file <- if (exists("run_config_file")) run_config_file else "config/jgz_catchment.yml"
source("src/jgz/jgz_helpers.R")

catch <- readRDS(sub("\\.dta$", ".rds", loc$catch_sample_file))

# ---- 1. Children of the catchment sample and their mother (KINDOUDERTAB, read in 01) ----
cohort_dat <- catch %>%
  transmute(RINPERSOONS = as_chr(rinpersoons), RINPERSOON = as_chr(rinpersoon),
            CBKSoortNr_Moeder = as_chr(rinpersoonsma), Rinpersoon_Moeder = as_chr(rinpersoonma)) %>%
  mutate(across(c(CBKSoortNr_Moeder, Rinpersoon_Moeder), function(x) ifelse(x == "", NA_character_, x)))
check_keys_jgz(cohort_dat, c("RINPERSOONS", "RINPERSOON"), "01b catchment children")
sample_size <- tibble::tibble(n_0_catchment_sample = nrow(cohort_dat))

# ---- 2. GBA: birth date, origin and generation as labels (as 01d) --------------------------
gba_kids <- read_cbs_jgz(loc$gba_persoon_file, cols = GBA_COLS_JGZ,
                         filter_in = list(RINPERSOON = cohort_dat$RINPERSOON)) %>%
  prep_gba_jgz() %>%
  select(-GBAGESLACHT)
cohort_dat <- cohort_dat %>% inner_join(gba_kids, by = c("RINPERSOONS", "RINPERSOON"))
rm(gba_kids)

# ---- 3. A known mother who is not a "G" person (as 01d and the newborns) ------------------
cohort_dat <- cohort_dat %>% filter(!is.na(Rinpersoon_Moeder), CBKSoortNr_Moeder != "G")
sample_size <- sample_size %>% mutate(n_1_with_mother = nrow(cohort_dat))
message(sprintf("Catchment children with a mother in KINDOUDERTAB: %s of %s",
                format(nrow(cohort_dat), big.mark = ","), format(sample_size$n_0_catchment_sample, big.mark = ",")))

gba_mothers <- read_cbs_jgz(loc$gba_persoon_file, cols = GBA_COLS_JGZ,
                            filter_in = list(RINPERSOON = cohort_dat$Rinpersoon_Moeder)) %>%
  prep_gba_jgz()
cohort_dat <- fill_origin_from_mother(cohort_dat, gba_mothers)
rm(gba_mothers)

check_keys_jgz(cohort_dat, c("RINPERSOONS", "RINPERSOON"), "01b cohort")
print(table(`birth year` = format(cohort_dat$birthdate, "%Y")))

# ---- 4. Write ---------------------------------------------------------------------------------
saveRDS(cohort_dat, file.path(loc$temp_folder, "01_cohort.rds"))
saveRDS(sample_size, file.path(loc$temp_folder, "01_sample_size.rds"))
