# IAA Career Services – Recruiting Tracker

An interactive **R Shiny** dashboard that gives NC State's Institute for Advanced Analytics (IAA) Career Services a near-real-time view of student recruiting: interviews, offers, acceptances, compensation and recruiting sources. It reads directly from the Google Sheet behind the student Google Form, so the dashboard updates as students submit responses, with no manual spreadsheet work.

### 🔗 [View the live dashboard](https://eli-carico-iaa-career-services-recruiting-tracker.share.connect.posit.cloud)

> **Note:** All data in this repository and in the live dashboard is **synthetic**. Students, emails, employers and salaries are fabricated for demonstration. The CSVs were loaded into Google Sheets to simulate real Google Form responses.

<!-- Add screenshots here, e.g.:
![Overview](docs/screenshots/overview.png)
-->

---

## The problem

Career Services collects recruiting updates from students through Google Forms. The responses lived in a spreadsheet that needed constant manual upkeep, which made it hard to:

- see where each student stands in the recruiting process,
- notice students who keep interviewing but aren't advancing,
- tell which employers and recruiting channels actually produce offers, and
- report salary and placement outcomes for the class.

The full brief is in [`docs/Visualization_Project.pdf`](docs/Visualization_Project.pdf).

## What the dashboard does

| Tab | What it shows |
|---|---|
| **Overview** | Headline KPIs (roster size, students reporting, interviews, offers, accepted positions, placement rate), a cumulative stage funnel, each student's furthest point reached, and monthly interview / offer / acceptance activity. |
| **Students** | Sortable table of every student with a color-coded status (*Placed*, *Needs support*, *No activity*, *Searching*). Click a row to open a **student profile**: stage counts, accepted position details, progress by company and every submission. |
| **Needs support** | Students with repeated early-round interviews (recruiter screens and first rounds) who haven't advanced, students with no activity, and a log of the challenging technical questions students reported. Each row links to the student's profile. |
| **Employers** | Top 10 employers by students interviewed, plus a full employer table with offer rates. Employers that interview many IAA students are flagged as **outreach targets**. |
| **Sources** | Interviews, offers and accepted positions by recruiting source (IAA Career Services, alumni, LinkedIn, career fairs, …), including offer rate and share of placements. |
| **Compensation** | Mean and median base salary, signing bonus and first-year total, a salary distribution in $5K bands, and a breakdown by employer, job title, work arrangement, state or cohort. |

**Sidebar filters** apply across every tab: cohort, student, employer and interview stage. Two adjustable thresholds control who is flagged as *needs support* (minimum early interviews without advancing, default 3) and which employers are *high-interest* (minimum students interviewed, default 5). Data refreshes automatically every 5 minutes or on demand with the **Refresh** button.

## How it works

```
Google Form ──► Google Sheet ──► googlesheets4 (service account) ──► Shiny app on Posit Connect Cloud
```

- **Data ingestion:** `googlesheets4` reads two tabs, the form responses (`employment_tracker_synthetic`) and the class roster (`student_roster`). On a hosted server it authenticates with a Google **service account**; locally it falls back to your own Google login.
- **Cleaning:** Form columns are matched by position, so long question headers don't matter. Names are normalized so `"Smith, Jane"` and `"Jane Smith"` match across tabs. The `company, role, department` text is split into fields, and the cohort (Aug–Jul academic year) is assigned from each student's first submission.
- **Source attribution:** Offers and acceptances inherit the recruiting source the student reported on interviews with the same company, so every outcome can be traced back to a channel.
- **Compensation parsing:** Free-text answers such as `"$120,000 base salary, $10,000 signing bonus"` are parsed into base salary, signing bonus, bonus % and relocation. First-year total = base + signing bonus.
- **Roster awareness:** Students on the roster who have never submitted still appear (as *No activity*), so the placement rate is measured against the whole class, not just those who report.

## The data

**`employment_tracker_synthetic.csv`** is one row per form submission (Aug 2026 – Jun 2027). Each submission is an **Interview** (644), **Offer** (87) or **Acceptance** (60) across 83 employers, with conditional questions for each type:

| Report type | Fields captured |
|---|---|
| Interview | company / role / department, interview stage, how they heard about the job, challenging technical questions |
| Offer | company and job title, whether they'd like to meet with Career Services |
| Acceptance | company and job title, compensation breakdown, location, working conditions |

**`student_roster.csv`** lists every enrolled student (`Last, First Name`, `UnityID`).

## Running it locally

**1. Install the packages** (R 4.1+):

```r
install.packages(c("shiny", "bslib", "dplyr", "tidyr", "stringr", "lubridate",
                   "DT", "plotly", "googlesheets4", "scales"))
```

**2a. Run offline with the bundled CSVs** (no Google account needed):

```r
Sys.setenv(USE_CSV_FILE = "data/employment_tracker_synthetic.csv")
shiny::runApp()
```

**2b. Or connect to your own Google Sheet:**

1. Upload both CSVs to a Google Sheet as tabs named `employment_tracker_synthetic` and `student_roster` (or point a real Google Form at the sheet).
2. Set `SHEET_URL` at the top of `app.R` to your sheet.
3. Run `shiny::runApp()`. The app prompts you to sign in with Google the first time.

## Deploying (Posit Connect Cloud)

The hosted app authenticates with a Google Cloud **service account** that has *Viewer* access to the sheet.

1. In Google Cloud, create a service account, enable the **Google Sheets API**, and download its JSON key.
2. Share the Google Sheet with the service account's email (`…@….iam.gserviceaccount.com`) as a **Viewer**.
3. In Posit Connect Cloud, add a secret environment variable **`GS4_SERVICE_ACCOUNT_JSON`** whose value is the full contents of the JSON key.
4. Deploy from this repository.
