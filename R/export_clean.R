# ---------------------------------------------------------------------------------------
# SLDP pilot: merged and cleaned patient-level data as CSV files (for the locked page).
#
# Sourced at the end of R/build_dashboard_data.R when SLDP_EXPORT_DIR is set. Writes two
# folders, never into docs/:
#   <SLDP_EXPORT_DIR>/deidentified/  Patient ID only; no names, phone numbers or staff names
#   <SLDP_EXPORT_DIR>/identified/    the same files plus names and phone numbers
# The workflow zips each folder and encrypts it with the DATA_PASSWORD secret
# (tools/encrypt_file.mjs); the dashboard decrypts it in the browser.
#
# Files (all linked by patient_id):
#   01_patients.csv          one row per registered patient (Form 1)
#   02_cem_participants.csv  one row per CEM participant, visits side by side (analysis-ready)
#   03_visits.csv            one row per CEM contact or visit (Form 2, long)
#   04_adverse_events.csv    one row per adverse event (CEM and Form 3 together)
#   05_form3_reports.csv     one row per Form 3 report
#   06_data_issues.csv       one row per flagged record
#   07_codebook.csv          one row per variable in files 01 to 06
#   README.txt               what was pulled, what was excluded, how it was cleaned
# ---------------------------------------------------------------------------------------
EXPORT_DIR <- Sys.getenv("SLDP_EXPORT_DIR")
if (nzchar(EXPORT_DIR)) tryCatch(local({
  log_msg("export: writing cleaned CSV files to ", EXPORT_DIR)

  # ---- Question labels and choice lists from the live forms
  survey_tbl <- function(form_key) {
    s <- raw[[form_key]]$form$survey
    if (is.null(s)) return(tibble(name = character(), label = character(), qtype = character(), list_name = character()))
    purrr::map_dfr(s, function(r) {
      lab <- r$label; if (is.list(lab)) lab <- lab[[1]]
      tibble(name = r$name %||% r$`$autoname` %||% NA_character_, label = as.character(lab %||% NA_character_),
             qtype = r$type %||% NA_character_, list_name = r$select_from_list_name %||% NA_character_)
    }) |> filter(!is.na(name)) |> distinct(name, .keep_all = TRUE) |>
      mutate(label = stringr::str_squish(gsub("<[^>]+>|\\*\\*|\\$\\{[^}]+\\}", "", label)))
  }
  SV <- list(registration = survey_tbl("registration"), cem = survey_tbl("cem"), adr = survey_tbl("adr"))

  # Replace choice codes with their labels (select_multiple: labels joined with "; ")
  label_codes <- function(df, form_key) {
    q <- SV[[form_key]] |> filter(qtype %in% c("select_one", "select_multiple"), name %in% names(df), !name %in% c("facility", "district", "facility_cem"))
    ch <- cb[[form_key]]$choices
    for (i in seq_len(nrow(q))) {
      col <- q$name[i]; x <- df[[col]]
      if (!is.character(x)) next
      chl <- ch |> filter(list_name == q$list_name[i])
      if (!nrow(chl)) next
      if (q$qtype[i] == "select_one") {
        lab <- chl$label[match(x, chl$code)]; df[[col]] <- ifelse(is.na(lab), x, lab)
      } else {
        df[[col]] <- vapply(x, function(v) {
          if (is.na(v) || v == "") return(NA_character_)
          codes <- strsplit(v, " ", fixed = TRUE)[[1]]; lab <- chl$label[match(codes, chl$code)]
          paste(ifelse(is.na(lab), codes, lab), collapse = "; ")
        }, character(1), USE.NAMES = FALSE)
      }
    }
    df
  }

  # Columns never released in the de-identified files
  ID_PATTERN <- paste0("(^|_)(first_name|last_name|other_names?|surname)$|phone|contact_name|caregiver_name|^f_name$|m_first_name|m_last_name|",
                       "interviewer|entry_name|full_name|instanceName|alt_name|alt_line|cg_name|cg_line|patient_card|gps|geolocation|address|landmark|_submitted_by|username|deviceid|imei")
  KOBO_META <- c("_attachments", "_status", "_tags", "_notes", "_validation_status", "_xform_id_string", "meta/instanceID", "formhub/uuid",
                 "_uuid", "start", "end", "today", "instanceID", "deprecatedID", "rootUuid", "__version__")
  tidy_out <- function(df) {
    df <- df[, !names(df) %in% KOBO_META & !startsWith(names(df), "_attach"), drop = FALSE]
    df <- df[, !vapply(df, function(x) is.list(x), logical(1)), drop = FALSE]
    # factors and logicals as plain text, dates as ISO
    for (c in names(df)) {
      x <- df[[c]]
      if (is.factor(x)) df[[c]] <- as.character(x)
      if (is.logical(x)) df[[c]] <- ifelse(is.na(x), NA_character_, ifelse(x, "Yes", "No"))
      if (inherits(x, "POSIXct")) df[[c]] <- format(x, "%Y-%m-%d %H:%M:%S")
      if (inherits(x, "Date")) df[[c]] <- format(x, "%Y-%m-%d")
    }
    # drop columns that are empty in every row
    keep <- vapply(df, function(x) any(!is.na(x) & x != ""), logical(1)) | names(df) %in% c("patient_id", "event_id", "facility")
    df[, keep, drop = FALSE]
  }
  move_first <- function(df, cols) df[, c(intersect(cols, names(df)), setdiff(names(df), cols)), drop = FALSE]

  vis_lab <- c(d0 = "Day 0", d3 = "Day 3", d7 = "Day 7", d14 = "Day 14", d28 = "Day 28", unscheduled = "Unscheduled")
  fac_lab <- fac_map |> select(facility, facility_name = facility_lbl, district_name = district_lbl, cem_site)

  # ---- 01 Patients (Form 1)
  patients <- reg |> select(-any_of(c("facility_lbl", "district_lbl", "cem_site"))) |>
    left_join(fac_lab, by = "facility") |> label_codes("registration") |>
    mutate(age_group = case_when(is.na(age_months) ~ NA_character_, age_months < 60 ~ "Under 5", age_months < 180 ~ "5-14", TRUE ~ "15 and over"),
           cem_site = ifelse(coalesce(cem_site, FALSE), "CEM site", "Non-CEM site")) |>
    move_first(c("patient_id", "facility", "facility_name", "district_name", "cem_site", "registration_date", "first_name", "last_name", "phone_final",
                 "sex", "age_years", "age_months", "age_group", "weight")) |> tidy_out()

  # ---- 03 Visits (Form 2, long)
  visits_out <- visits |> left_join(fac_lab |> select(facility, facility_name), by = "facility") |> label_codes("cem") |>
    mutate(visit_label = unname(vis_lab[visit])) |>
    move_first(c("patient_id", "visit_record_id", "visit", "visit_label", "visit_date", "facility", "facility_name", "mode", "completed")) |>
    arrange(patient_id, visit_date) |> tidy_out()

  # ---- 02 CEM participants (wide)
  vs_w <- visit_status |> select(patient_id, visit, due, done_date, status, n_fail, on_time) |>
    mutate(visit = sub("^d", "day", visit)) |>
    tidyr::pivot_wider(names_from = visit, values_from = c(due, done_date, status, n_fail, on_time), names_glue = "{visit}_{.value}")
  ord <- unlist(lapply(c("day0", "day3", "day7", "day14", "day28"), function(v) paste0(v, c("_due", "_done_date", "_status", "_n_fail", "_on_time"))))
  vs_w <- vs_w[, c("patient_id", intersect(ord, names(vs_w))), drop = FALSE]
  d28o <- visit_status |> filter(visit == "d28") |> transmute(patient_id, n_missed,
            day28_outcome = case_when(done ~ "Completed Day 28", exit_status %in% "died" ~ "Died", exit_status %in% "withdrawn" ~ "Withdrew",
                                      exit_status %in% "lost" | n_missed >= LTFU_MISSED ~ "Lost to follow-up",
                                      TODAY <= window_end ~ "Still in follow-up", TRUE ~ "Day 28 not done"))
  cem_cols <- c("patient_id", "facility", "facility_lbl", "district_lbl", "first_name", "last_name", "phone_final", "alt_contact_name", "alt_contact_phone",
                "caregiver_name", "caregiver_relation", "sex", "age_years", "age_months", "weight", "pq_dose_mg", "mg_per_kg", "day0", "g6pd_grp",
                "hb_d0", "hb_grade_d0", "hb_d3", "hb_change", "hb_drop", "haemolysis", "n_events", "any_ae", "any_serious", "first_onset", "ae_time",
                "hosp_any", "preg_found", "exit_status", "exit_date", "last_contact", "person_days")
  participants <- cohort |> select(any_of(cem_cols)) |> rename(any_of(c(facility_name = "facility_lbl", district_name = "district_lbl", day0_date = "day0",
                                                                          g6pd_status = "g6pd_grp", anaemia_grade_d0 = "hb_grade_d0"))) |>
    label_codes("registration") |> left_join(vs_w, by = "patient_id") |> left_join(d28o, by = "patient_id") |>
    mutate(age_group = case_when(is.na(age_months) ~ NA_character_, age_months < 60 ~ "Under 5", age_months < 180 ~ "5-14", TRUE ~ "15 and over"),
           ltfu = coalesce(n_missed, 0) >= LTFU_MISSED | exit_status %in% "lost") |> tidy_out()

  # ---- 04 Adverse events (CEM and Form 3)
  ev_all <- bind_rows(cem_events, adr_events)
  sign_lab <- function(x, form_key) {
    if (!length(x)) return(character())
    lists <- SV[[form_key]] |> filter(qtype == "select_multiple", grepl("sign|symptom", name))
    chl <- cb[[form_key]]$choices |> filter(list_name %in% lists$list_name) |> distinct(code, .keep_all = TRUE)
    vapply(x, function(v) { if (is.na(v) || v == "") return(NA_character_); codes <- strsplit(v, " ", fixed = TRUE)[[1]]
      lab <- chl$label[match(codes, chl$code)]; paste(ifelse(is.na(lab), codes, lab), collapse = "; ") }, character(1), USE.NAMES = FALSE)
  }
  events_out <- if (nrow(ev_all)) ev_all |>
    mutate(signs = ifelse(source == "cem", sign_lab(signs, "cem"), sign_lab(signs, "adr")),
           source = ifelse(source == "cem", "CEM (Form 2)", "Form 3 report"),
           intensity = stringr::str_to_sentence(intensity)) |>
    left_join(fac_lab |> select(facility, facility_name), by = "facility") |>
    move_first(c("event_id", "patient_id", "source", "facility", "facility_name", "onset", "signs", "intensity", "serious", "criteria", "outcome")) |> tidy_out()
    else tibble(event_id = character(), patient_id = character())

  # ---- 05 Form 3 reports
  form3 <- adr |> select(-any_of(c("facility_lbl", "cem_site"))) |> left_join(fac_lab |> select(facility, facility_name), by = "facility") |>
    label_codes("adr") |> move_first(c("event_id", "patient_id", "report_type", "facility", "facility_name", "report_date", "onset")) |> tidy_out()

  # ---- 06 Data issues
  issues_out <- issue_log |> left_join(fac_lab |> select(facility, facility_name), by = "facility") |>
    move_first(c("severity", "check", "form", "patient_id", "facility", "facility_name")) |> arrange(match(severity, c("Critical", "Major", "Minor")), check) |> tidy_out()

  files <- list(`01_patients.csv` = list(patients, "registration"), `02_cem_participants.csv` = list(participants, "registration"),
                `03_visits.csv` = list(visits_out, "cem"), `04_adverse_events.csv` = list(events_out, "cem"),
                `05_form3_reports.csv` = list(form3, "adr"), `06_data_issues.csv` = list(issues_out, NA))

  # ---- 07 Codebook
  derived <- c(patient_id = "Patient ID (links all files)", facility_name = "Facility name", district_name = "District", cem_site = "CEM site or non-CEM site",
               age_group = "Age group (Under 5, 5-14, 15 and over)", sldp_given = "Single low-dose primaquine given (derived)", cem_in = "Enrolled in CEM (derived)",
               visit_label = "Visit (label)", day0_date = "Day 0 (date primaquine given)", g6pd_status = "G6PD status", hb_d0 = "Day 0 haemoglobin (g/dL)",
               hb_d3 = "Day 3 haemoglobin (g/dL)", hb_change = "Change in Hb, Day 3 minus Day 0 (g/dL)", hb_drop = "Hb fall of 2 g/dL or more",
               haemolysis = "Any haemolysis warning sign", anaemia_grade_d0 = "Day 0 anaemia grade", n_events = "Number of adverse events (CEM)",
               any_ae = "Any adverse event", any_serious = "Any serious adverse event", ae_time = "Days from Day 0 to first adverse event",
               first_onset = "Onset of first adverse event", ltfu = "Lost to follow-up (2 missed contacts or closed as lost)",
               day28_outcome = "Day 28 outcome", n_missed = "Scheduled contacts missed", person_days = "Days of follow-up",
               serious = "Serious adverse event", report_lag = "Days from onset to report", on_time = "Reported on time (7 days serious, 28 other)",
               sus_sldp = "SLDP suspected", sus_act = "ACT suspected", resolved = "Resolved", death = "Death", source = "Where the event was recorded",
               severity = "Issue severity", check = "Data-quality check", form = "Form")
  cbk <- purrr::imap_dfr(files, function(x, fname) {
    df <- x[[1]]; sv <- if (is.na(x[[2]])) SV$registration[0, ] else SV[[x[[2]]]]
    if (!ncol(df)) return(NULL)
    tibble(file = fname, variable = names(df)) |>
      left_join(sv |> select(variable = name, question = label, form_type = qtype, list_name), by = "variable") |>
      mutate(label = coalesce(question, unname(derived[variable])),
             form_type = ifelse(form_type %in% c("calculate", "note"), NA, form_type),
             type = coalesce(form_type, vapply(variable, function(v) { z <- df[[v]]
               if (is.numeric(z)) "number" else if (all(is.na(z) | grepl("^\\d{4}-\\d{2}-\\d{2}$", z))) "date" else "text" }, character(1))),
             values = vapply(seq_along(variable), function(i) {
               ln <- list_name[i]; if (!is.na(ln)) { ch <- cb[[x[[2]]]]$choices; ch <- ch[ch$list_name %in% ln, ]; return(paste(head(ch$label, 25), collapse = " | ")) }
               z <- unique(na.omit(df[[variable[i]]])); if (!is.numeric(df[[variable[i]]]) && length(z) <= 8 && length(z) > 0) paste(sort(z), collapse = " | ") else ""
             }, character(1)),
             source = ifelse(is.na(form_type), "derived or system", paste("collected:", c(registration = "Form 1", cem = "Form 2", adr = "Form 3")[x[[2]]]))) |>
      select(file, variable, label, type, values, source)
  })

  readme <- function(kind) c(
    "SLDP PILOT, GREATER ACCRA: MERGED AND CLEANED DATA",
    "National Malaria Elimination Programme (NMEP)",
    "",
    paste0("Version: ", kind),
    paste0("Data pulled from KoboToolbox: ", format(Sys.time(), "%Y-%m-%d %H:%M GMT")),
    paste0("Pilot start used: ", format(PILOT_START), "   Reference date: ", format(TODAY)),
    "",
    "FILES (all linked by patient_id)",
    sprintf("  01_patients.csv          %5d rows  one row per registered patient (Form 1)", nrow(patients)),
    sprintf("  02_cem_participants.csv  %5d rows  one row per CEM participant; Day 0 to Day 28 side by side", nrow(participants)),
    sprintf("  03_visits.csv            %5d rows  one row per CEM contact or visit (Form 2)", nrow(visits_out)),
    sprintf("  04_adverse_events.csv    %5d rows  one row per adverse event, CEM and Form 3 together", nrow(events_out)),
    sprintf("  05_form3_reports.csv     %5d rows  one row per Form 3 report", nrow(form3)),
    sprintf("  06_data_issues.csv       %5d rows  one row per record flagged by the automatic checks", nrow(issues_out)),
    "  07_codebook.csv                     one row per variable: question wording, type, allowed values",
    "",
    "CLEANING APPLIED",
    paste0("  - Training records (first name TEST) removed: Form 1 ", n_test[["form1"]], ", Form 2 ", n_test[["form2"]], ", Form 3 ", n_test[["form3"]], "."),
    "  - Form 1: where a Patient ID was submitted more than once, the latest submission is kept.",
    "  - Choice codes replaced by their labels as worded in the forms; multiple answers joined with '; '.",
    "  - Dates written as YYYY-MM-DD; yes/no flags as Yes/No; empty columns dropped.",
    "  - Derived variables added (age group, CEM site, Hb change, haemolysis signs, visit status, Day 28 outcome, LTFU).",
    "  - Records with problems are NOT deleted: they are listed in 06_data_issues.csv.",
    "  - Facility codes kept and facility names added.",
    "",
    if (kind == "de-identified") c("PRIVACY: this version has no names, phone numbers or staff names. Patient IDs are kept so that files can be linked.")
    else c("PRIVACY: this version contains patient names and phone numbers. Keep it on a password-protected device,",
           "do not e-mail it unencrypted, and delete copies that are no longer needed."),
    "",
    "READING IN R",
    "  library(readr); library(dplyr)",
    "  pts  <- read_csv('01_patients.csv');  cem <- read_csv('02_cem_participants.csv')",
    "  vis  <- read_csv('03_visits.csv');    ae  <- read_csv('04_adverse_events.csv')",
    "  full <- cem |> left_join(pts, by = 'patient_id', suffix = c('', '_form1'))")

  # Free-text answers can contain a phone number or a name typed by staff: blank those parts in the de-identified set
  PHONE_RX <- "\\+?233[0-9]{9}|\\b0[235][0-9]{8}\\b"
  pat_names <- unique(na.omit(c(reg$first_name, reg$last_name, reg$caregiver_name, reg$alt_contact_name)))
  pat_names <- unique(unlist(strsplit(stringr::str_squish(pat_names), " "))); pat_names <- pat_names[nchar(pat_names) >= 3]
  NAME_RX <- if (length(pat_names)) paste0("\\b(", paste(stringr::str_replace_all(pat_names, "([.|()\\^{}+$*?\\[\\]\\\\])", "\\\\\\1"), collapse = "|"), ")\\b") else NULL
  scrub <- function(df, fname) {
    for (c in names(df)) {
      if (!is.character(df[[c]]) || c %in% c("patient_id", "event_id", "facility", "facility_name", "district_name")) next
      x <- df[[c]]; n0 <- sum(grepl(PHONE_RX, x, perl = TRUE))
      x <- gsub(PHONE_RX, "[phone removed]", x, perl = TRUE)
      n1 <- 0; if (!is.null(NAME_RX)) { n1 <- sum(grepl(NAME_RX, x, perl = TRUE)); x <- gsub(NAME_RX, "[name removed]", x, perl = TRUE) }
      if (n0 + n1) log_msg("export: de-identified ", fname, " / ", c, ": ", n0, " phone and ", n1, " name mention(s) blanked")
      df[[c]] <- x
    }
    df
  }

  write_set <- function(dir, deid) {
    unlink(dir, recursive = TRUE); dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    for (fname in names(files)) {
      df <- files[[fname]][[1]]
      if (deid) df <- scrub(df[, !grepl(ID_PATTERN, names(df), ignore.case = TRUE), drop = FALSE], fname)
      utils::write.csv(df, file.path(dir, fname), row.names = FALSE, na = "", fileEncoding = "UTF-8")
    }
    cb_out <- if (deid) scrub(cbk |> filter(!grepl(ID_PATTERN, variable, ignore.case = TRUE)), "07_codebook.csv") else cbk
    utils::write.csv(cb_out, file.path(dir, "07_codebook.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")
    writeLines(readme(if (deid) "de-identified" else "identified (contains names and phone numbers)"), file.path(dir, "README.txt"))
  }
  write_set(file.path(EXPORT_DIR, "deidentified"), TRUE)
  write_set(file.path(EXPORT_DIR, "identified"), FALSE)

  # Safety check: the de-identified set must not contain a name or a phone number
  dtxt <- paste(unlist(lapply(list.files(file.path(EXPORT_DIR, "deidentified"), full.names = TRUE), readLines, warn = FALSE)), collapse = "\n")
  nm <- unique(na.omit(c(reg$first_name, reg$last_name))); nm <- nm[nchar(nm) >= 3]
  bad <- grepl(PHONE_RX, dtxt, perl = TRUE) || any(vapply(nm, function(n) grepl(paste0("(^|,|\")", n, "(,|\"|$)"), dtxt), logical(1)))
  if (bad) { unlink(file.path(EXPORT_DIR, "deidentified"), recursive = TRUE); stop("A name or phone number was found in the de-identified export; not publishing it.") }
  log_msg("export: ", nrow(patients), " patients, ", nrow(participants), " CEM participants, ", nrow(visits_out), " visits, ", nrow(events_out), " events")
}), error = function(e) {
  # The dashboard still updates if the export fails; the locked page then says the dataset is unavailable
  log_msg("export FAILED (dashboard not affected): ", conditionMessage(e)); unlink(EXPORT_DIR, recursive = TRUE)
})
