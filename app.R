# IAA Career Services - Recruiting Tracker (R Shiny)
# install.packages(c("shiny","bslib","dplyr","tidyr","stringr","lubridate","DT","plotly","googlesheets4","scales"))
library(shiny); library(bslib); library(dplyr); library(tidyr); library(stringr)
library(lubridate); library(DT); library(plotly); library(googlesheets4); library(scales)

# ---- Settings ---------------------------------------------------------------
SHEET_URL  <- "https://docs.google.com/spreadsheets/d/1E3tNtkkdLS6hyoNuG8JA2mya1YwITKnb8Z4Extgc6I0/edit"
SHEET_NAME   <- "employment_tracker_synthetic"  # tab with the form responses
ROSTER_SHEET <- "student_roster"                 # tab listing every enrolled student
REFRESH_MS <- 5 * 60 * 1000   # auto-refresh every 5 minutes
CSV_TEST   <- Sys.getenv("USE_CSV_FILE", "")  # e.g. Sys.setenv(USE_CSV_FILE="data/employment_tracker_synthetic.csv") to test offline
ROSTER_CSV <- Sys.getenv("ROSTER_CSV_FILE", "data/student_roster.csv")  # roster used in offline (CSV) mode
STAGES <- c("Recruiter Screening", "First Round", "Second Round", "Final Round")
EARLY  <- STAGES[1:2]
LATE   <- c("Second Round", "Final Round", "Superday", "Panel Interview", "Case Study Presentation")

# ---- Google auth: service account if a key file exists (hosted), else your own login (local)
if (!nzchar(CSV_TEST)) {
  sa_json <- Sys.getenv("GS4_SERVICE_ACCOUNT_JSON", "")   # hosted: full JSON key stored as a secret variable
  sa_file <- Sys.getenv("GS4_SERVICE_ACCOUNT", "service-account.json")
  if (nzchar(sa_json)) gs4_auth(path = sa_json)
  else if (file.exists(sa_file)) gs4_auth(path = sa_file)
  else gs4_auth()   # local: your own Google login
}

load_raw <- function() {
  if (nzchar(CSV_TEST)) return(read.csv(CSV_TEST, colClasses = "character", check.names = FALSE))
  suppressMessages(read_sheet(SHEET_URL, sheet = SHEET_NAME, col_types = "c"))   # quiets the "New names:" note about the repeated question headers
}

# Roster tab: one row per enrolled student (name column = first column whose header contains "name", else column 1)
load_roster <- function() {
  if (nzchar(CSV_TEST) && !file.exists(ROSTER_CSV)) return(NULL)
  r <- if (nzchar(CSV_TEST)) read.csv(ROSTER_CSV, colClasses = "character", check.names = FALSE)
       else read_sheet(SHEET_URL, sheet = ROSTER_SHEET, col_types = "c")
  col <- names(r)[str_detect(names(r), regex("name", ignore_case = TRUE))][1]
  if (is.na(col)) col <- names(r)[1]
  tibble(student = str_squish(r[[col]])) |> filter(!is.na(student), student != "") |> distinct()
}
# Name key so "Smith, Jane" and "Jane Smith" match across tabs
name_key <- function(x) vapply(str_split(str_squish(str_replace_all(str_to_lower(x), "[^a-z0-9]+", " ")), " "),
                               function(w) paste(sort(w), collapse = " "), character(1))

# ---- Cleaning (columns are matched by position, in form order) -------------------
prep <- function(raw, ros = NULL) {
  stopifnot(ncol(raw) >= 14)
  d <- as.data.frame(raw[, 1:14], stringsAsFactors = FALSE)
  names(d) <- c("ts", "email", "student", "type", "iv_role", "stage", "source", "challenge",
                "offer_role", "meet_cs", "acc_role", "comp_text", "location", "conditions")
  d[] <- lapply(d, function(x) na_if(str_squish(as.character(x)), ""))
  d$ts <- parse_date_time(d$ts, c("mdY HMS", "mdY HM", "mdY", "Ymd HMS"), quiet = TRUE)
  d <- as_tibble(d) |> filter(!is.na(student), !is.na(type), !is.na(ts))
  if (!is.null(ros) && nrow(ros) > 0)   # use the roster's spelling of each name
    d$student <- coalesce(ros$student[match(name_key(d$student), name_key(ros$student))], d$student)

  parts <- str_split_fixed(coalesce(d$iv_role, d$offer_role, d$acc_role, ""), ",\\s*", 3)
  d <- d |> mutate(
    company = na_if(parts[, 1], ""), role = na_if(parts[, 2], ""), dept = na_if(parts[, 3], ""),
    stage_grp = if_else(type == "Interview", if_else(stage %in% STAGES, stage, "Other"), NA_character_),
    source = replace_na(source, "Not reported"),
    source = if_else(source == "Institute", "IAA Career Services (Institute)", source))

  # Cohort = academic year (Aug-Jul) of the student's first submission
  d <- d |> group_by(student) |> mutate(first_ts = min(ts)) |> ungroup() |>
    mutate(ay = as.integer(year(first_ts)) - as.integer(month(first_ts) < 8),
           cohort = sprintf("%d-%02d", ay, (ay + 1L) %% 100L))

  # Offers/acceptances inherit the source reported on that student's interviews at the same company
  pair_src <- d |> filter(type == "Interview", source != "Not reported") |> arrange(ts) |>
    group_by(student, company) |> summarise(pair_source = dplyr::first(source), .groups = "drop")
  d <- d |> left_join(pair_src, by = c("student", "company")) |>
    mutate(pair_source = coalesce(pair_source, "Not reported"))

  # Compensation parsing (free text -> numbers)
  num  <- function(x) as.numeric(str_remove_all(x, "[$,]"))
  grab <- function(x, pat) num(str_match(x, pat)[, 2])
  d |> mutate(
    base       = coalesce(grab(comp_text, "\\$([0-9,]+)\\s*base"), grab(comp_text, "\\$([0-9,]+)")),
    signing    = replace_na(grab(comp_text, "\\$([0-9,]+)\\s*signing"), 0),
    bonus_pct  = replace_na(grab(comp_text, "([0-9.]+)\\s*%"), 0),
    relocation = replace_na(grab(comp_text, "\\$([0-9,]+)\\s*relocation"), 0),
    total_comp = base + signing,   # first-year total = base salary + signing bonus (no % bonus, no relocation)
    arrangement = str_to_sentence(str_extract(conditions, regex("^(hybrid|remote|fully on-site|on-site)", ignore_case = TRUE))),
    state = str_extract(location, "[A-Z]{2}$"))
}

nice <- function(x) { x <- str_replace_all(x, "_", " "); paste0(toupper(substr(x, 1, 1)), substring(x, 2)) }   # "first_rd" -> "First rd"
usd  <- function(x) dollar(x, accuracy = 1)   # whole dollars, no decimals
is_none <- function(x) coalesce(str_detect(str_to_lower(str_squish(x)),   # TRUE for answers that report nothing hard
  "^(no|none|nope|nah|n/?a|nothing|nothing new|nothing really|not really|not realy|not this round)[.! ]*$|^no[,.] "), TRUE)
dt <- function(df, order = NULL, scrollx = TRUE, search = TRUE, colnames = nice(names(df)), ...) datatable(df, rownames = FALSE, filter = "none", colnames = colnames, fillContainer = FALSE,
  options = c(list(paging = FALSE, info = FALSE, searching = search, scrollX = scrollx), if (!is.null(order)) list(order = order)), ...)  # all rows, no paging; fillContainer = FALSE keeps natural height (no inner scroll box)
vb <- function(title, value) value_box(title = title, value = value)
# Plain Bootstrap card for tables: unlike bslib card(), it never gets squeezed into a fixed-height scroll box
tcard <- function(title, ...) div(class = "card mb-3", div(class = "card-header", title), div(class = "card-body", ...))

# Hide sort arrows on unsorted columns (the sorted column keeps its arrow); covers both DataTables versions
SORT_CSS <- "
table.dataTable thead .sorting:before, table.dataTable thead .sorting:after { display: none !important; }
table.dataTable thead .sorting { background-image: none !important; }
table.dataTable thead th:not(.dt-ordering-asc):not(.dt-ordering-desc) .dt-column-order { display: none !important; }
.navbar { background-color: #CC0000 !important; }
.navbar .navbar-brand, .navbar .nav-link { color: #FFFFFF !important; }
.navbar .nav-link:hover:not(.active) { background-color: rgba(0,0,0,.25) !important; border-radius: 4px; }
.navbar .nav-link.active { background-color: transparent !important; color: #000000 !important; border-radius: 0; border-bottom: 3px solid #000000 !important; box-shadow: none !important; }
#refresh, #reset { background-color: #CC0000 !important; border-color: #CC0000 !important; color: #FFFFFF !important; }
#refresh:hover, #reset:hover { background-color: #990000 !important; border-color: #990000 !important; }
.recalculating { opacity: 1 !important; }   /* no gray/foggy fade while outputs refresh */
.sidebar-content { padding: 0.6rem 0.7rem !important; gap: 0.2rem !important; }
.sidebar .shiny-input-container { margin-bottom: 0.15rem !important; }
.sidebar label, .sidebar .control-label { font-size: 1rem; margin-bottom: 0.1rem; line-height: 1.2; }
.sidebar .btn { padding: 0.3rem 0.5rem; font-size: 1.05rem; white-space: nowrap; }
.sidebar hr { margin: 0.3rem 0; }
.sidebar .selectize-input, .sidebar .form-control { min-height: 2.2rem !important; padding: 0.3rem 0.5rem !important; font-size: 1rem; }
#updated { font-size: 0.92rem; white-space: nowrap; margin: 0; }
"

# Student profile page, reused on the Students and Needs support tabs (sfx keeps the output ids unique)
profile_panel <- function(sfx, back_id, back_label) tagList(
  actionButton(back_id, back_label, icon = icon("arrow-left"), class = "mb-3", style = "background-color:#CC0000;border-color:#CC0000;color:#FFFFFF;"),
  tcard(textOutput(paste0("prof_title", sfx)), uiOutput(paste0("prof_vb", sfx)), uiOutput(paste0("accept_ui", sfx)),
        h6(strong("Progress by company")), DTOutput(paste0("prog_tbl", sfx)),
        br(), h6(strong("All submissions (most recent first)")), DTOutput(paste0("ev_tbl", sfx))))

# Shiny/bslib "busy indicators" gray out and overlay a spinner on outputs while they recalculate; turn them off (needs shiny >= 1.9)
busy_off <- if ("useBusyIndicators" %in% getNamespaceExports("shiny")) shiny::useBusyIndicators(spinners = FALSE, pulse = FALSE, fade = FALSE)

# ---- UI ---------------------------------------------------------------------
ui <- page_navbar(
  title = "IAA Recruiting Tracker", theme = bs_theme(version = 5, bootswatch = "flatly"), header = tagList(tags$head(tags$style(HTML(SORT_CSS))), busy_off), fillable = FALSE,  # pages scroll instead of squeezing content
  sidebar = sidebar(open = "always",
    actionButton("refresh", "Refresh from Google Sheet", class = "btn-primary w-100"),
    textOutput("updated"), hr(),
    actionButton("reset", "Reset filters", class = "btn-primary w-100 mb-1"),
    selectizeInput("cohort", "Cohort", NULL, multiple = TRUE, options = list(placeholder = "All")),
    selectizeInput("student", "Student", NULL, multiple = TRUE, options = list(placeholder = "All")),
    selectizeInput("employer", "Employer", NULL, multiple = TRUE, options = list(placeholder = "All")),
    selectizeInput("stage", "Interview stage", c(STAGES, "Other"), multiple = TRUE, options = list(placeholder = "All")),
    hr(),
    numericInput("thr", HTML("Additional Support Students:<br>Minimum early interviews,<br>but do not advance"), 3, min = 1),
    numericInput("emp_thr", HTML("High-Interest Employer:<br>Minimum students interviewed"), 5, min = 1)),
  nav_panel("Overview", uiOutput("vb"),
    layout_columns(col_widths = c(6, 6),
      card(card_header("Students reaching each stage (cumulative)"), plotlyOutput("funnel", height = "450px")),
      card(card_header("Students by the furthest point they have reached"), plotlyOutput("furthest", height = "450px"))),
    h5("Activity by month"),
    layout_columns(col_widths = c(4, 4, 4),
      card(card_header(textOutput("mo_t_Interview")), plotlyOutput("mo_Interview", height = "400px")),
      card(card_header(textOutput("mo_t_Offer")), plotlyOutput("mo_Offer", height = "400px")),
      card(card_header(textOutput("mo_t_Acceptance")), plotlyOutput("mo_Acceptance", height = "400px")))),
  nav_panel("Students",
    conditionalPanel("!output.has_student", tcard("Select a student row for their profile", DTOutput("stu_tbl"))),
    conditionalPanel("output.has_student", profile_panel("", "back", "Back to all students"))),
  nav_panel("Needs support",
    conditionalPanel("!output.has_ns",
      uiOutput("ns_vb"),
      tcard("Students who need support (repeated early-round interviews, none advanced)", DTOutput("flag_tbl")),
      tcard("Students with no activity", DTOutput("noact_tbl")),
      tcard("Challenging questions and technical concepts", DTOutput("hard_tbl"))),
    conditionalPanel("output.has_ns", profile_panel("_ns", "back_ns", "Back to students who need support"))),
  nav_panel("Employers",
    uiOutput("emp_vb"),
    card(card_header("Top 10 employers by students interviewed"), plotlyOutput("emp_plot", height = "620px")),
    tcard("Employer activity (outreach targets are flagged)", DTOutput("emp_tbl"))),
  nav_panel("Sources", uiOutput("src_vb"), card(card_header("Interviews, offers, and accepted positions by recruiting source"), plotlyOutput("src_plot", height = "480px")),
    tcard("Recruiting source details: interviews, offers, and accepted positions", DTOutput("src_tbl"))),
  nav_panel("Compensation", uiOutput("sal_vb"),
    card(card_header("Base salary distribution ($5,000 bands)"), plotlyOutput("sal_plot", height = "480px")),
    selectInput("sal_grp", "Compare by", c("Employer" = "company", "Job title" = "role", "Work arrangement" = "arrangement", "State" = "state", "Cohort" = "cohort"), width = "300px"),
    tcard("Compensation details: base salary, signing bonus, and first-year total", DTOutput("sal_tbl")))
)

# ---- Server -----------------------------------------------------------------
server <- function(input, output, session) {
  stamp <- reactiveVal(Sys.time())
  roster_rv <- reactiveVal(NULL)
  raw <- reactive({
    input$refresh; invalidateLater(REFRESH_MS)
    d <- withProgress(message = "Loading Google Sheet...", { ros <- load_roster(); roster_rv(ros); prep(load_raw(), ros) })
    stamp(Sys.time()); d
  })
  all_students <- reactive(sort(unique(c(roster_rv()$student, raw()$student))))   # roster + anyone only in the tracker
  output$updated <- renderText(paste("Last refreshed:", format(stamp(), "%b %d, %I:%M %p", tz = "America/New_York")))

  observe({
    d <- raw()
    updateSelectizeInput(session, "cohort", choices = sort(unique(d$cohort), decreasing = TRUE), selected = isolate(input$cohort))
    updateSelectizeInput(session, "student", choices = all_students(), selected = isolate(input$student))
    updateSelectizeInput(session, "employer", choices = sort(unique(d$company)), selected = isolate(input$employer))
  })

  observeEvent(input$reset, {   # clear the four filters and put the two minimums back to their defaults (3 and 5)
    for (id in c("cohort", "student", "employer", "stage")) updateSelectizeInput(session, id, selected = character(0))
    updateNumericInput(session, "thr", value = 3)
    updateNumericInput(session, "emp_thr", value = 5)
  })

  fd <- reactive({
    sel <- function(x, v) if (length(v)) x %in% v else TRUE
    raw() |> filter(sel(cohort, input$cohort), sel(student, input$student), sel(company, input$employer)) |>
      filter(type != "Interview" | sel(stage_grp, input$stage))
  })

  thr   <- reactive({ v <- input$thr; if (is.null(v) || is.na(v)) 3 else v })
  emp_n <- reactive({ v <- input$emp_thr; if (is.null(v) || is.na(v)) 5 else v })
  stu <- reactive({
    s <- fd() |> group_by(student, cohort) |> summarise(
      last_report = as.Date(max(ts)), companies = n_distinct(company, na.rm = TRUE),
      accepted_pos = paste(unique(paste0(company, if_else(is.na(role), "", paste0(" / ", role)))[type == "Acceptance"]), collapse = "; "),
      interviews = sum(type == "Interview"), screens = sum(stage == "Recruiter Screening", na.rm = TRUE),
      first_rd = sum(stage == "First Round", na.rm = TRUE), second_rd = sum(stage == "Second Round", na.rm = TRUE),
      final_rd = sum(stage == "Final Round", na.rm = TRUE),
      top_rd = suppressWarnings(max(c(0, match(stage, STAGES)), na.rm = TRUE)),
      early = sum(stage %in% EARLY), late = sum(stage %in% LATE),
      offers = sum(type == "Offer"), accepted = sum(type == "Acceptance"),
      wants_meeting = if_else(any(meet_cs == "Yes", na.rm = TRUE), "Yes", ""), .groups = "drop")
    # With no filters on, also list roster students who have not submitted anything yet (all zeros)
    if (!length(input$cohort) && !length(input$employer) && !length(input$stage)) {
      extra <- setdiff(if (length(input$student)) input$student else all_students(), s$student)
      if (length(extra)) s <- bind_rows(s, tibble(student = extra, cohort = NA_character_))
    }
    s |> mutate(across(where(is.numeric), ~ replace_na(.x, 0)), wants_meeting = replace_na(wants_meeting, ""), accepted_pos = replace_na(accepted_pos, "")) |>
      mutate(rk = case_when(accepted > 0 ~ 6, offers > 0 ~ 5, TRUE ~ top_rd),   # furthest-stage rank: 1-4 = interview stages, 5 = offer, 6 = accepted
             furthest = case_when(accepted > 0 ~ "Accepted", offers > 0 ~ "Offer", top_rd > 0 ~ STAGES[pmax(top_rd, 1)],
                                  interviews > 0 ~ "Other interview type only", TRUE ~ "No interviews reported"),
             flag = if_else(early >= thr() & late + offers == 0, "Needs support", ""))
  })

  # Overview
  output$vb <- renderUI({
    d <- fd(); n <- n_distinct(d$student); roster_n <- nrow(stu())
    off <- n_distinct(d$student[d$type == "Offer"]); acc <- n_distinct(d$student[d$type == "Acceptance"])
    layout_columns(fill = FALSE, col_widths = 3,   # 4 per row = 2 rows of 4
      vb("Students in roster", comma(roster_n)), vb("Students reporting", comma(n)),
      vb("Interviews", comma(sum(d$type == "Interview"))), vb("Employers", comma(n_distinct(d$company[d$type == "Interview"]))),
      vb("Offers", comma(sum(d$type == "Offer"))), vb("Students with offers", comma(off)),
      vb("Accepted positions", comma(sum(d$type == "Acceptance"))), vb("Placement rate (of roster)", percent(acc / max(roster_n, 1), 1)))
  })
  hbar <- function(f, lv) plot_ly(f, x = ~n, y = ~factor(step, levels = rev(lv)), type = "bar", orientation = "h",
                                  marker = list(color = "#CC0000"), text = ~n, textposition = "outside", cliponaxis = FALSE) |>
    layout(yaxis = list(title = ""), xaxis = list(title = "Students"))
  output$funnel <- renderPlotly({   # students who reached each stage or went further
    s <- stu(); lv <- c(STAGES, "Offer", "Accepted")
    hbar(tibble(step = lv, n = sapply(seq_along(lv), function(i) sum(s$rk >= i))), lv)
  })
  output$furthest <- renderPlotly({   # each student counted once, at the furthest point reached
    lv <- c("No interviews reported", "Other interview type only", STAGES, "Offer", "Accepted")
    f <- stu() |> count(step = furthest) |> right_join(tibble(step = lv), by = "step") |> mutate(n = replace_na(n, 0)) |>
      filter(n > 0 | !step %in% lv[1:2])
    hbar(f, lv)
  })
  for (tp in c("Interview", "Offer", "Acceptance")) local({   # one bar chart per measure, each with its own scale
    tp <- tp; lab <- c(Interview = "Interviews", Offer = "Offers", Acceptance = "Acceptances")[[tp]]
    mo <- reactive({   # every month in the whole data range, so all three charts share the same axis (zeros included)
      rng <- as.Date(floor_date(range(raw()$ts), "month"))
      tibble(month = seq(rng[1], rng[2], by = "month")) |>
        left_join(fd() |> filter(type == tp) |> mutate(month = as.Date(floor_date(ts, "month"))) |> count(month), by = "month") |>
        mutate(n = replace_na(n, 0L))
    })
    output[[paste0("mo_", tp)]] <- renderPlotly(
      plot_ly(mo(), x = ~month, y = ~n, type = "bar", marker = list(color = "#CC0000")) |>
        layout(xaxis = list(title = "", type = "date", tickformat = "%b %Y", dtick = "M1", tickangle = -45), yaxis = list(title = lab)))
    output[[paste0("mo_t_", tp)]] <- renderText(paste0(lab, " by month (total: ", comma(sum(mo()$n)), ")"))
  })

  # Students + profile
  stu_disp <- reactive(stu() |> arrange(student) |>   # alphabetical
    mutate(last_report = coalesce(format(last_report), ""),
           status = case_when(accepted > 0 ~ "Placed", flag != "" ~ "Needs support",
                              interviews == 0 & offers == 0 ~ "No activity", TRUE ~ "Searching")) |>
    select(student, last_report, status, companies, interviews, offers, accepted_pos))
  output$stu_tbl <- renderDT({
    dt(stu_disp(), order = list(list(0, "asc")), selection = "single", scrollx = FALSE,
       colnames = c("Student", "Last report date", "Status", "Companies", "Interviews", "Offers", "Accepted")) |>
      formatStyle(c(1, 2), `white-space` = "nowrap") |>                       # name and date stay on one line
      formatStyle(3, fontWeight = "bold", color = styleEqual(c("Placed", "Needs support", "No activity", "Searching"),
                                                              c("#6F7D1C", "#990000", "#D14905", "#4156A1")))
  })
  sel <- reactiveVal(NULL)   # student whose profile is open (NULL = show the student table)
  observeEvent(input$stu_tbl_rows_selected, { r <- input$stu_tbl_rows_selected; if (length(r)) sel(stu_disp()$student[r]) })
  observeEvent(input$back, { sel(NULL); selectRows(dataTableProxy("stu_tbl"), NULL) })
  output$has_student <- reactive(!is.null(sel())); outputOptions(output, "has_student", suspendWhenHidden = FALSE)
  picked <- reactive({ req(sel()); sel() })
  make_profile <- function(sfx, who) {   # who() = name of the student whose profile is open
    o <- function(id) paste0(id, sfx)
    output[[o("prof_title")]] <- renderText(paste("Profile:", who()))
    output[[o("prof_vb")]] <- renderUI({
      d <- fd() |> filter(student == who()); n <- function(s) sum(d$stage %in% s)
      layout_columns(fill = FALSE, col_widths = 2,
        vb("Recruiter screens", n("Recruiter Screening")), vb("First rounds", n("First Round")),
        vb("Second rounds", n("Second Round")), vb("Final rounds", n("Final Round")),
        vb("Job offers", sum(d$type == "Offer")), vb("Acceptances", sum(d$type == "Acceptance")))
    })
    output[[o("accept_ui")]] <- renderUI({   # shown only when the student has an acceptance
      a <- fd() |> filter(student == who(), type == "Acceptance")
      req(nrow(a) > 0)
      heads <- c("Company", "Role", "Compensation", "Location", "Work conditions")
      cols <- a[, c("company", "role", "comp_text", "location", "conditions")]
      tagList(h6(strong("Accepted position")),
        tags$table(class = "table table-sm", tags$thead(tags$tr(lapply(heads, tags$th))),
          tags$tbody(lapply(seq_len(nrow(a)), function(i) tags$tr(lapply(cols[i, ], function(v) tags$td(if (is.na(v)) "" else v)))))),
        br())
    })
    output[[o("prog_tbl")]] <- renderDT({
      fd() |> filter(student == who(), !is.na(company)) |> mutate(rk = match(stage, STAGES)) |>
        group_by(company) |> summarise(role = dplyr::first(na.omit(role)), interviews = sum(type == "Interview"),
          furthest_stage = { r <- suppressWarnings(max(rk, na.rm = TRUE)); if (is.finite(r)) STAGES[r] else "Other" },
          offer = if_else(any(type == "Offer"), "Yes", ""), accepted = if_else(any(type == "Acceptance"), "Yes", ""), .groups = "drop") |>
        datatable(rownames = FALSE, class = "compact", fillContainer = FALSE, colnames = c("Company", "Role", "Interviews", "Furthest stage", "Offer", "Accepted"),
                  options = list(dom = "t", paging = FALSE, ordering = FALSE))   # small summary table
    })
    output[[o("ev_tbl")]] <- renderDT({
      fd() |> filter(student == who()) |> arrange(desc(ts)) |> mutate(date = format(ts, "%Y-%m-%d")) |>
        select(date, type, company, role, stage, challenge, wants_meeting = meet_cs) |>
        dt(order = list(list(0, "desc")), scrollx = FALSE, class = "compact")
    })
  }
  make_profile("", picked)

  # Needs support
  hard <- reactive(fd() |> filter(type == "Interview", !is.na(challenge), !is_none(challenge)))   # real answers only, not "no" / "not really"
  output$ns_vb <- renderUI({
    st <- stu_disp()
    layout_columns(fill = FALSE, col_widths = 4,
      vb("Students who need support", comma(sum(st$status == "Needs support"))),
      vb("Students with no activity", comma(sum(st$status == "No activity"))),
      vb("Hard questions reported", comma(nrow(hard()))))
  })
  noact_df <- reactive(stu_disp() |> filter(status == "No activity") |> select(student))
  output$noact_tbl <- renderDT(dt(noact_df(), order = list(list(0, "asc")), search = FALSE, selection = "single", colnames = "Student"))
  flag_df <- reactive(stu() |> filter(flag != "") |> arrange(desc(early)) |>
    select(student, cohort, early_round_interviews = early, recruiter_screens = screens, first_rounds = first_rd,
           second_rounds = second_rd, final_rounds = final_rd))
  output$flag_tbl <- renderDT(dt(flag_df(), order = list(list(2, "desc")), search = FALSE, selection = "single"))
  sel_ns <- reactiveVal(NULL)   # student whose profile is open from this tab (NULL = show the lists)
  observeEvent(input$flag_tbl_rows_selected, { r <- input$flag_tbl_rows_selected; if (length(r)) sel_ns(flag_df()$student[r]) })
  observeEvent(input$noact_tbl_rows_selected, { r <- input$noact_tbl_rows_selected; if (length(r)) sel_ns(noact_df()$student[r]) })
  observeEvent(input$hard_tbl_rows_selected, { r <- input$hard_tbl_rows_selected; if (length(r)) sel_ns(hard_df()$student[r]) })
  observeEvent(input$back_ns, { sel_ns(NULL); for (id in c("flag_tbl", "noact_tbl", "hard_tbl")) selectRows(dataTableProxy(id), NULL) })
  output$has_ns <- reactive(!is.null(sel_ns())); outputOptions(output, "has_ns", suspendWhenHidden = FALSE)
  picked_ns <- reactive({ req(sel_ns()); sel_ns() })
  make_profile("_ns", picked_ns)
  hard_df <- reactive(hard() |> arrange(desc(ts)) |> mutate(date = format(ts, "%Y-%m-%d")) |> select(student, date, company, stage, challenge))
  output$hard_tbl <- renderDT({
    hard_df() |>
      dt(order = list(list(1, "desc")), scrollx = FALSE, selection = "single",
         colnames = c("Student", "Date", "Company", "Interview type", "Technical concepts or question")) |>
      formatStyle(c(1, 2), `white-space` = "nowrap")
  })

  # Employers
  emp <- reactive({
    fd() |> filter(!is.na(company)) |> group_by(company) |> summarise(
      students = n_distinct(student[type == "Interview"]), interviews = sum(type == "Interview"),
      students_2nd_round_plus = n_distinct(student[stage %in% LATE]),
      offers = sum(type == "Offer"), accepted = sum(type == "Acceptance"), .groups = "drop") |>
      mutate(offers_per_student = if_else(students > 0, offers / students, NA_real_),
             outreach_target = if_else(students >= emp_n(), "Target", "")) |>
      arrange(desc(interviews), desc(students))
  })
  output$emp_plot <- renderPlotly({
    top <- emp() |> arrange(desc(students), desc(interviews)) |> head(10)
    # reversed y-axis: top employer first, and within each employer the bars (and legend) read students, offers, accepted from the top
    plot_ly(top, y = ~company, x = ~students, type = "bar", orientation = "h", name = "Students interviewed", marker = list(color = "#4156A1")) |>
      add_bars(x = ~offers, name = "Offers", marker = list(color = "#D14905")) |>
      add_bars(x = ~accepted, name = "Accepted", marker = list(color = "#6F7D1C")) |>
      layout(barmode = "group", bargap = 0.1, xaxis = list(title = "Count"), legend = list(traceorder = "normal"),
             yaxis = list(title = "", autorange = "reversed", categoryorder = "array", categoryarray = top$company))
  })
  output$emp_vb <- renderUI({
    e <- emp()
    layout_columns(fill = FALSE, col_widths = 3,
      vb("Employers interviewing", comma(sum(e$interviews > 0))),
      vb("Employers with offers", comma(sum(e$offers > 0))),
      vb("Employers with acceptances", comma(sum(e$accepted > 0))),
      vb("High-interest employers", comma(sum(e$outreach_target == "Target"))))
  })
  output$emp_tbl <- renderDT({
    e <- emp() |> rename(students_interviewed = students, offer_rate = offers_per_student) |>
      select(company, outreach_target, students_interviewed, interviews, offers, accepted, offer_rate)
    dt(e, order = list(list(2, "desc"))) |> formatPercentage(match("offer_rate", names(e)), 0)   # default sort: students interviewed
  })

  # Sources
  src <- reactive({
    fd() |> group_by(source = pair_source) |> summarise(
      times_used = n_distinct(paste(student, company)[type == "Interview"]),   # distinct student-company opportunities that came from this source
      interviews = sum(type == "Interview"), students = n_distinct(student[type == "Interview"]),
      offers = sum(type == "Offer"), accepted = sum(type == "Acceptance"), .groups = "drop") |>
      mutate(offer_rate = offers / pmax(times_used, 1), share_of_placements = accepted / pmax(sum(accepted), 1)) |>
      arrange(desc(times_used)) |>
      select(source, times_used, interviews, students, offers, accepted, offer_rate, share_of_placements)
  })
  output$src_vb <- renderUI({
    x <- src(); xs <- x |> filter(source != "Not reported"); req(nrow(xs) > 0)   # "Not reported" can't be the top source
    short <- function(x) sub("IAA Career Services (Institute)", "Institute", x, fixed = TRUE)   # shorter label for the blocks
    t1 <- xs[which.max(xs$times_used), ]; t2 <- xs[which.max(xs$offers), ]
    inst <- x$share_of_placements[x$source == "IAA Career Services (Institute)"]
    layout_columns(fill = FALSE, col_widths = 4,
      vb("Top source by times used", paste0(short(t1$source), " (", t1$times_used, ")")),
      vb("Top source by offer", paste0(short(t2$source), " (", t2$offers, ")")),
      vb("Placement % via Institute", percent(if (length(inst)) inst else 0, 1)))
  })
  output$src_plot <- renderPlotly({
    plot_ly(src(), x = ~reorder(source, -interviews), y = ~interviews, type = "bar", name = "Interviews", marker = list(color = "#4156A1")) |>
      add_bars(y = ~offers, name = "Offers", marker = list(color = "#D14905")) |>
      add_bars(y = ~accepted, name = "Accepted", marker = list(color = "#6F7D1C")) |>
      layout(barmode = "group", xaxis = list(title = "", tickangle = -45), yaxis = list(title = "Count"))
  })
  output$src_tbl <- renderDT({
    x <- src(); dt(x, order = list(list(1, "desc"))) |> formatPercentage(match(c("offer_rate", "share_of_placements"), names(x)), 0)
  })

  # Salary
  acc <- reactive(fd() |> filter(type == "Acceptance", !is.na(base)))
  output$sal_vb <- renderUI({
    a <- acc()
    layout_columns(fill = FALSE, vb("Accepted offers with salary", nrow(a)),
      vb("Base salary (mean / median)", paste(usd(mean(a$base)), "/", usd(median(a$base)))),
      vb("Signing bonus (mean / median)", paste(usd(mean(a$signing)), "/", usd(median(a$signing)))),
      vb("First-year total (mean / median)", paste(usd(mean(a$total_comp, na.rm = TRUE)), "/", usd(median(a$total_comp, na.rm = TRUE)))))
  })
  output$sal_plot <- renderPlotly({   # accepted offers per $5,000 band of base salary (empty bands shown as 0)
    a <- acc(); req(nrow(a) > 0)
    lo <- floor(min(a$base) / 5000) * 5000; hi <- floor(max(a$base) / 5000) * 5000
    bands <- tibble(start = seq(lo, hi, by = 5000)) |>
      left_join(a |> count(start = floor(base / 5000) * 5000), by = "start") |>
      mutate(n = replace_na(n, 0L), label = paste0("$", start / 1000, "K-", (start + 5000) / 1000, "K"))
    plot_ly(bands, x = ~factor(label, levels = label), y = ~n, type = "bar", marker = list(color = "#CC0000"),
            text = ~n, textposition = "outside", cliponaxis = FALSE) |>
      layout(xaxis = list(title = "Base salary band", tickangle = -45), yaxis = list(title = "Accepted offers"))
  })
  output$sal_tbl <- renderDT({
    g <- input$sal_grp
    labs <- c(company = "Employer", role = "Job title", arrangement = "Work arrangement", state = "State", cohort = "Cohort")
    res <- acc() |> group_by(group = .data[[g]]) |> summarise(acceptances = n(), mean_base = mean(base), median_base = median(base),
      mean_signing = mean(signing), median_signing = median(signing),
      mean_total = mean(total_comp, na.rm = TRUE), median_total = median(total_comp, na.rm = TRUE), .groups = "drop") |>
      arrange(desc(acceptances))
    names(res)[1] <- labs[[g]]
    dt(res, order = list(list(1, "desc"))) |> formatCurrency(3:8, digits = 0)   # default sort: acceptances
  })
  for (id in c("vb", "ns_vb", "emp_vb", "src_vb", "sal_vb")) outputOptions(output, id, suspendWhenHidden = FALSE)
}

shinyApp(ui, server)
