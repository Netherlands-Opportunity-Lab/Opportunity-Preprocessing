# =============================================================================
# JGZ catchment -- one-off check: measured children living outside the catchment area
#
# Action point of the meeting with Bastian on 08-12-2026: are there children
# with a JGZ measurement while their address (GBA) is outside the catchment
# area of the organisation that measured them, e.g. because the file
# (dossier) was transferred after a move?
#
# Not a pipeline step (not run by P_2_1_run_all.R or P_2_1_run_cohort.R): run
# once, by hand. Catchment step 05 asks the reverse question (PC4s with high
# coverage that are missing from the PC4 list).
#
# Unit: one contact = one row of the contact-moment files of jgz step 01c
# (cm_<visit>.rds: one row per child x age with at least one recorded item).
# Per contact:
#   org      organisation that saw the child (codes as in the PC4 file)
#   dat_a    date of the contact
#   pc4      PC4 of the GBA address on that date (01b)
#   postcode postcode the organisation recorded itself
# Status of the GBA PC4 against resources/jgz_pc4gebieden.csv (with the same
# correction as catchment 01: Verian 8080 -> 8180):
#   "own area"                 PC4 in the area of `org`, contact before `einde`
#   "own area, after einde"    PC4 was in the area of `org`, but the contact is
#                              after the area's end date (org 7 and 10 only)
#   "area of another org"      PC4 in the area of another organisation
#   "outside all areas"        PC4 not in the PC4 file
#   "no GBA postcode"          no address/postcode found in 01b
# Signals for a file transfer after a move, for contacts outside the own area:
#   jgz_pc4_in_own_area        the postcode the organisation recorded is in its
#                              own area (the file still has the old address)
#   earlier_in_own_area        the child had an earlier contact (earlier visit
#                              in `visits` below) with the same organisation
#                              while living in its own area
#
#   Input : contact-moment files (loc$contact_moment_folder of config/jgz.yml),
#           resources/jgz_pc4gebieden.csv
#   Output: H:/JGZ-Pilot-Data/check_outside_catchment.xlsx (out_file below)
#             by_org_visit    contacts and children per org x visit x status, with %
#             signals         contacts outside the own area by org x status x the
#                             two file-transfer signals
#             by_year         contacts per org x calendar year x status
#             pc4_outside     contacts and children per org x GBA PC4 for the PC4s
#                             outside the own area (largest first)
#             settings
#
# INTERNAL ONLY: small counts, per organisation, including org 12. Never export.
#
# Run from the repository root (after jgz steps 01a-01c):
#   setwd("H:/Opportunity-Preprocessing"); source("src/jgz_catchment/check_outside_catchment.R")
# =============================================================================

jgz_config_file <- "config/jgz_catchment.yml"   # PC4 file and corrections
source("src/jgz/jgz_helpers.R")
suppressPackageStartupMessages(library(openxlsx))
options(scipen = 999)

# the contact-moment files are a location of the jgz cohort
cm_folder <- config::get("file_locations", file = "config/jgz.yml")$contact_moment_folder
out_file  <- "H:/JGZ-Pilot-Data/check_outside_catchment.xlsx"

# Visits to check (01c names). The outcomes use 2years, 3years and 3years9m;
# 14months and 18months are only read for the "earlier contact" signal.
visits        <- c("14months", "18months", "2years", "3years", "3years9m")
visits_report <- c("2years", "3years", "3years9m")


# ---- 1. PC4 -> organisation, with end date -------------------------------------------
area <- read.csv(loc$catch_pc4_org_file, colClasses = "character") %>%
  transmute(org = as.integer(org), pc4 = as.integer(postcode_4),
            einde = as.Date(ifelse(einde %in% c(".", ""), "29991231", einde), format = "%Y%m%d"))
for (fix in cfg$catch_pc4_corrections) {
  hit <- area$org == fix$org & area$pc4 == fix$from
  area$pc4[hit] <- as.integer(fix$to)
  message(sprintf("PC4 correction for org %s: %s -> %s (%d row)", fix$org, fix$from, fix$to, sum(hit)))
}
# one row per org x PC4 (latest end date if a PC4 is listed twice for one org)
area <- area %>% group_by(org, pc4) %>% summarise(einde = max(einde), .groups = "drop")
message(sprintf("PC4 file: %d org x PC4 rows, %d distinct PC4s", nrow(area), length(unique(area$pc4))))


# ---- 2. Contacts ---------------------------------------------------------------------
contacts <- bind_rows(lapply(visits, function(k) {
  f <- file.path(cm_folder, paste0("cm_", k, ".rds"))
  if (!file.exists(f)) stop("Contact-moment file not found: ", f, " (run jgz step 01c first)")
  readRDS(f) %>%
    transmute(RINPERSOONS = as_chr(RINPERSOONS), RINPERSOON = as_chr(RINPERSOON),
              visit = k, org = as.integer(org), dat_a,
              pc4_gba = as.integer(pc4),
              pc4_jgz = suppressWarnings(as.integer(postcode)))
}))
contacts$visit_nr <- match(contacts$visit, visits)
message(sprintf("Contacts read: %s", format(nrow(contacts), big.mark = ",")))


# ---- 3. Status per contact -------------------------------------------------------------
check <- contacts %>%
  left_join(rename(area, pc4_gba = pc4), by = c("org", "pc4_gba")) %>%
  mutate(
    status = case_when(
      is.na(pc4_gba)                  ~ "no GBA postcode",
      !is.na(einde) & dat_a <= einde  ~ "own area",
      !is.na(einde)                   ~ "own area, after einde",
      pc4_gba %in% area$pc4           ~ "area of another org",
      TRUE                            ~ "outside all areas"),
    jgz_pc4_in_own_area = paste(org, pc4_jgz) %in% paste(area$org, area$pc4),
    year = as.integer(format(dat_a, "%Y"))
  ) %>%
  select(-einde)

# Earlier contact with the same organisation while living in its own area
in_area_visits <- check %>%
  filter(status == "own area") %>%
  group_by(RINPERSOONS, RINPERSOON, org) %>%
  summarise(first_in_area = min(visit_nr), .groups = "drop")
check <- check %>%
  left_join(in_area_visits, by = c("RINPERSOONS", "RINPERSOON", "org")) %>%
  mutate(earlier_in_own_area = !is.na(first_in_area) & first_in_area < visit_nr) %>%
  select(-first_in_area)

status_levels <- c("own area", "own area, after einde", "area of another org",
                   "outside all areas", "no GBA postcode")
outside <- c("own area, after einde", "area of another org", "outside all areas")
rep <- check %>% filter(visit %in% visits_report) %>%
  mutate(status = factor(status, levels = status_levels),
         visit  = factor(visit, levels = visits_report))


# ---- 4. Tables -------------------------------------------------------------------------
by_org_visit <- rep %>%
  group_by(org, visit, status) %>%
  summarise(contacts = n(), children = n_distinct(RINPERSOONS, RINPERSOON), .groups = "drop") %>%
  group_by(org, visit) %>%
  mutate(pct_contacts = round(100 * contacts / sum(contacts), 2)) %>%
  ungroup() %>% arrange(org, visit, status)

signals <- rep %>%
  filter(status %in% outside) %>%
  count(org, status, jgz_pc4_in_own_area, earlier_in_own_area, name = "contacts") %>%
  arrange(org, status, desc(contacts))

by_year <- rep %>%
  count(org, year, status, name = "contacts") %>%
  group_by(org, year) %>%
  mutate(pct_contacts = round(100 * contacts / sum(contacts), 2)) %>%
  ungroup() %>% arrange(org, year, status)

pc4_outside <- rep %>%
  filter(status %in% outside) %>%
  group_by(org, status, pc4_gba) %>%
  summarise(contacts = n(), children = n_distinct(RINPERSOONS, RINPERSOON),
            share_jgz_pc4_in_own_area = round(mean(jgz_pc4_in_own_area), 2),
            first_year = min(year, na.rm = TRUE), last_year = max(year, na.rm = TRUE),
            .groups = "drop") %>%
  arrange(org, desc(contacts))

print(as.data.frame(by_org_visit))
print(as.data.frame(signals))


# ---- 5. Write ---------------------------------------------------------------------------
settings <- data.frame(
  setting = c("run date", "contact-moment folder", "PC4 file", "visits reported",
              "visits read (earlier-contact signal)", "note"),
  value   = c(as.character(Sys.Date()), cm_folder, loc$catch_pc4_org_file,
              paste(visits_report, collapse = ", "), paste(visits, collapse = ", "),
              "INTERNAL ONLY: small counts, incl. org 12. Never export."),
  stringsAsFactors = FALSE)

wb <- createWorkbook()
sheets <- list(by_org_visit = by_org_visit, signals = signals, by_year = by_year,
               pc4_outside = pc4_outside, settings = settings)
for (s in names(sheets)) {
  addWorksheet(wb, s)
  writeData(wb, s, as.data.frame(sheets[[s]]))
}
saveWorkbook(wb, out_file, overwrite = TRUE)
message("Written: ", out_file)
