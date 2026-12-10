# ---------------------------------------------------------------------------------------
# Plain-English labels for every variable in the cleaned CSV export (R/export_clean.R).
# Collected fields take the question wording from the live Kobo forms; this file labels
# the variables that the forms do not word for us: Kobo system fields, values the forms
# calculate, fields pulled from Form 1 into Forms 2 and 3, and variables the pipeline derives.
# ---------------------------------------------------------------------------------------

DERIVED_LABELS <- c(
  # identifiers and places
  patient_id = "Patient ID (links all files)", facility = "Facility code", facility_name = "Facility name",
  district = "District code", district_name = "District", cem_site = "CEM site or non-CEM site",
  event_id = "Adverse event ID (links an event's first report and its updates)", visit_record_id = "Visit record ID",
  patient_uuid = "Internal record key (Form 1)", visit_uuid = "Internal record key (Form 2)", report_uuid = "Internal record key (Form 3)",
  # Kobo system fields
  `_id` = "Kobo record number", `_submission_time` = "Date and time the form reached Kobo (GMT)", `_index` = "Kobo row number",
  `_parent_index` = "Kobo parent row number", `_version_` = "Form version used", `__version__` = "Form version used",
  `meta/rootUuid` = "Kobo root record key", start_time = "Time the form was opened on the device", end_time = "Time the form was finished on the device",
  submission_time = "Date and time the form reached Kobo (GMT)", submission_date = "Date the form reached Kobo",
  # Form 1 derived
  age_years = "Age in years (from age in months)", age_months = "Age in months", age_group = "Age group (Under 5, 5-14, 15 and over)",
  age_band = "Age band (<5, 5-14, 15-24, 25-44, 45+)", weight_band = "Weight band used for dosing (kg)",
  reg_week = "Week of registration (Monday)", pf = "P. falciparum positive (Yes/No)", eligible = "Passed the SLDP eligibility screen (Yes/No)",
  sldp_given = "Single low-dose primaquine given (Yes/No)", cem_in = "Enrolled in CEM (Yes/No)", act_given = "ACT dispensed (Yes/No)",
  not_elig_reason = "Main reason not eligible for SLDP (first criterion met, in screening order)",
  sldp_stage = "Where the patient left the SLDP cascade (Given, Declined, Not eligible, ...)",
  dose_ok = "Primaquine dose matched a dosing table (Yes/No)", pq_dose_mg = "Primaquine dose given (mg)",
  mg_per_kg = "Primaquine dose per kg of body weight (mg/kg)", parasite_density = "Parasite density (per microlitre)",
  phone_final = "Patient or caregiver phone number (confirmed)",
  # Form 2 derived
  visit = "Visit (Day 0, Day 3, Day 7, Day 14, Day 28, Unscheduled)", visit_label = "Visit (label)", visit_date = "Date of the visit or call",
  day0_date = "Day 0: date primaquine was given (pulled from Form 1)", done = "Contact successful / visit done (Yes/No)",
  phone = "Contact by telephone (Yes/No)", status_date = "Date of the participant's status change", m_date = "Date the participant left follow-up",
  h_next_attempt = "Date set for the next call attempt", onset = "Date the adverse event started", stop_date = "Date the adverse event stopped",
  focal_date = "Date the CEM focal person was informed", which_all = "Products suspected of causing the event (codes)",
  days_since_day0 = "Days since Day 0 at this visit", timing_off = "Visit outside its scheduled window (Yes/No)",
  # CEM participants (wide)
  day0 = "Day 0: date primaquine was given", g6pd_status = "G6PD status recorded at Day 0", hb_d0 = "Day 0 haemoglobin (g/dL)",
  hb_d3 = "Day 3 haemoglobin (g/dL)", hb_change = "Change in haemoglobin, Day 3 minus Day 0 (g/dL)", hb_drop = "Haemoglobin fell by 2 g/dL or more (Yes/No)",
  anaemia_grade_d0 = "Day 0 anaemia grade (from Hb)", haemolysis = "Any haemolysis warning sign: Hb fall, dark urine, jaundice or haemolysis-type event (Yes/No)",
  n_events = "Number of adverse events recorded in CEM", any_ae = "Any adverse event (Yes/No)", any_serious = "Any serious adverse event (Yes/No)",
  first_onset = "Date of the first adverse event", ae_time = "Days from Day 0 to the first adverse event", hosp_any = "Hospitalised during follow-up (Yes/No)",
  preg_found = "Pregnancy found during follow-up (Yes/No)", exit_status = "How the participant left follow-up (completed, withdrawn, lost, died)",
  exit_date = "Date the participant left follow-up", last_contact = "Date of the last successful contact", person_days = "Days of follow-up contributed",
  n_missed = "Number of scheduled contacts missed", ltfu = "Lost to follow-up: 2 missed contacts or closed as lost (Yes/No)",
  day28_outcome = "Day 28 outcome (Completed, Lost to follow-up, Withdrew, Died, Still in follow-up, Day 28 not done)",
  # adverse events
  source = "Where the event was recorded (CEM Form 2 or Form 3 report)", signs = "Signs and symptoms of the event",
  first_record = "Date the event was first recorded", n_records = "Number of records for this event (first report and updates)",
  n_updates = "Number of follow-up updates for this event", intensity = "Intensity (Mild, Moderate, Severe)", serious = "Serious adverse event (Yes/No)",
  criteria = "Seriousness criteria met", outcome = "Outcome of the event", stopped = "Was the suspected medicine stopped",
  informed_date = "Date reported (focal person informed, or Form 3 report date)", last_record = "Date of the latest record for this event",
  sus_sldp = "SLDP suspected (Yes/No)", sus_act = "ACT suspected (Yes/No)", sus_other = "Another medicine suspected (Yes/No)",
  hospitalised = "Hospitalised because of the event (Yes/No)", transfused = "Blood transfusion given (Yes/No)", death = "Death (Yes/No)",
  report_lag = "Days from onset to report", report_target = "Reporting deadline in days (7 serious, 28 other)",
  on_time = "Reported within the deadline (Yes/No)", resolved = "Event resolved (Yes/No)", reported = "Event reported (Yes/No)",
  through = "How the Form 3 report reached the programme", pregnant = "Patient pregnant at the time of the event (Yes/No)",
  # Form 3 derived
  report_date = "Date of the Form 3 report", cem_participant = "Patient was a CEM participant (Yes/No)",
  # data issues
  severity = "Issue severity (Critical, Major, Minor)", check = "Data-quality check that flagged the record", form = "Form the issue was found in")


# Values the forms calculate (no question wording in the form)
DERIVED_LABELS <- c(DERIVED_LABELS,
  uuid = "Device record key", form_open_date = "Date the form was opened on the device", device_id = "ID of the phone or tablet used",
  region = "Region", facility_cem = "Facility is a CEM site (yes/no, from the facility list)", pf_positive = "P. falciparum positive (from the test result)",
  scr_pf = "Screening check: P. falciparum confirmed", scr_age = "Screening check: age 1 year or older", eligibility = "Eligibility result of the screen (eligible / not eligible)",
  clinician_disagrees = "Clinician overrode the eligibility result", act_start_date = "Date the ACT course started",
  rec_dose = "Recommended primaquine dose from the dosing table (mg)", rec_dose_label = "Recommended primaquine dose (text shown to the officer)",
  act_rec_dose = "Recommended ACT dose from the dosing table", act_rec_dose_label = "Recommended ACT dose (text shown to the officer)",
  rec_mg_label = "Recommended dose in mg (text shown to the officer)", dose_flag = "Dose given differs from both dosing tables (yes/no)",
  full_name = "Patient's full name", age_label = "Age as shown on the form summary", sex_label = "Sex as shown on the form summary",
  unit_label = "Unit shown for the age entered", elig_label = "Eligibility result as shown on the form summary", pq_label = "Primaquine summary shown on the form",
  cem_label = "CEM enrolment summary shown on the form", instanceName = "Record title in Kobo (Patient ID, date)",
  strength_mg = "Primaquine tablet strength used (mg)", tablets = "Number of primaquine tablets given", tablets_label = "Tablets given (text shown to the officer)",
  dose_basis = "Dosing table the dose followed (weight, age, both)", with_food = "Primaquine taken with food",
  pq_date = "Date and time primaquine was given", completed = "Contact successful / visit done (yes/no, as recorded)",
  reg_found = "Patient ID found in Form 1 on the device", sex = "Sex", consent_refused = "Participant declined consent at Day 0",
  ds = "Days since Day 0 on the visit date", done_d0 = "Day 0 already recorded for this patient", done_d3 = "Day 3 already recorded for this patient",
  done_d7 = "Day 7 already recorded for this patient", done_d14 = "Day 14 already recorded for this patient", done_d28 = "Day 28 already recorded for this patient",
  suggest_visit = "Visit the form suggested from the days since Day 0", suggest_label = "Suggested visit (text shown to the officer)",
  due_day = "Scheduled day of this visit (days after Day 0)", grace = "Grace window for this visit (days)", visit_key = "Patient and visit key (to spot duplicates)",
  prior_completed = "This visit was already completed earlier", dup_visit_label = "Duplicate-visit warning shown to the officer",
  status_now = "Participant status recorded at this contact", d3_due = "Day 3 due date", d7_due = "Day 7 due date", d14_due = "Day 14 due date", d28_due = "Day 28 due date",
  hb_drop_now = "Hb fell by 2 g/dL or more at this visit", hb_tick_n = "Number of Hb checks recorded", death_ae_n = "Number of adverse events with death recorded",
  guard_hb = "Form check: Hb value confirmed", guard_death = "Form check: death confirmed", completed_label = "Visit result (text shown to the officer)",
  alert_label = "Alert shown to the officer at this visit", ae_label = "Adverse event summary shown to the officer",
  d0_hb = "Day 0 haemoglobin brought forward (g/dL)", hb_alert = "Haemoglobin alert at this visit", d0_hb_lookup = "Day 0 haemoglobin looked up from the earlier visit (g/dL)",
  any_ae_n = "Number of adverse events recorded at this visit", facility_lbl = "Facility name")

VISIT_WORD <- c(day0 = "Day 0", day3 = "Day 3", day7 = "Day 7", day14 = "Day 14", day28 = "Day 28")
WIDE_WORD <- c(due = "due date", done_date = "date done", status = "status (Completed, Due now, Overdue, Missed, Upcoming, Not yet due, Exited)",
               n_fail = "number of unsuccessful contact attempts", on_time = "done within the grace window (Yes/No)")
SECTION_WORD <- c(f = "Day 0 visit", g = "Day 3 visit", h = "Day 7/14/28 call", u = "Unscheduled visit", ae = "Adverse event",
                  a = "Patient", b = "Reaction", c = "Outcome", s = "Seriousness", p = "Suspected product", x = "Exposure", m = "Management")

humanise <- function(v) { s <- gsub("_+", " ", v); paste0(toupper(substr(s, 1, 1)), substring(s, 2)) }

# label_variable(): best available label for one variable
#   v: variable name; sv: survey table of the form the file comes from (name, label, qtype); sv1: Form 1 survey table
label_variable <- function(v, sv, sv1) {
  q <- sv$label[match(v, sv$name)]
  if (!is.na(q) && nzchar(q) && !sv$qtype[match(v, sv$name)] %in% c("calculate", "hidden")) return(list(q, "form question"))
  if (!is.na(DERIVED_LABELS[v])) return(list(unname(DERIVED_LABELS[v]), "derived or system"))
  if (!is.na(q) && nzchar(q)) return(list(q, "calculated in the form"))
  m <- regmatches(v, regexec("^(day0|day3|day7|day14|day28)_(due|done_date|status|n_fail|on_time)$", v))[[1]]
  if (length(m)) return(list(paste0(VISIT_WORD[m[2]], ": ", WIDE_WORD[m[3]]), "derived (visit schedule)"))
  if (startsWith(v, "r_")) {                                   # pulled from Form 1 into Forms 2 and 3
    base <- sub("^r_", "", v); b <- sv1$label[match(base, sv1$name)]
    if (is.na(b) || !nzchar(b)) b <- if (!is.na(DERIVED_LABELS[base])) unname(DERIVED_LABELS[base]) else humanise(base)
    return(list(paste0("From Form 1: ", b), "pulled from Form 1"))
  }
  p <- sub("_.*$", "", v)
  if (p %in% names(SECTION_WORD) && grepl("_", v)) return(list(paste0(SECTION_WORD[p], ": ", tolower(humanise(sub("^[a-z]+_", "", v)))), "calculated in the form"))
  list(humanise(v), "derived or system")
}
