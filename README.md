# GCE Cumulative Funnel Dashboard

An interactive Shiny dashboard for analyzing Graduate and Continuing Education enrollment funnel performance across programs and majors.

This application provides year-over-year cumulative funnel reporting with flexible comparison modes, robust date handling, exportable tables, and CRM-style snapshot analysis.

Designed for enrollment managers, admissions teams, and institutional analysts who need fast operational insight into application pipeline performance.

---

## Features

- 📊 Interactive cumulative funnel tables
- 🧮 Separate tracking for:
  - Suspects
  - Prospects
  - Application Starts
  - Application Submits
  - Admits
  - Deposits
- 📅 Fiscal year cumulative comparison logic (“YoY freeze”)
- 🏷️ Program-level and major-level reporting
- 🔍 Optional major filtering
- 🧹 Automatic exclusion of placeholder/unassigned majors
- 🎨 Compact publication-ready table styling using `gt`
- 📈 Delta and percent-change highlighting
- 💾 Export tables as:
  - CSV
  - PNG
- ⚙️ Dual counting modes:
  - FY cumulative
  - Entry term snapshot

---

## Dashboard Modes

### FY Cumulative (YoY Freeze)

Compares the current fiscal year against the previous fiscal year using the same month/day cutoff.

Example:

- FY2026 through October 15
vs.
- FY2025 through October 15

This creates cleaner operational year-over-year comparisons.

---

### Entry Term Snapshot (CRM-style)

Counts records based strictly on assigned entry term rather than date progression.

Useful for reconciling with CRM dashboards or enrollment census reporting.

---

## Tech Stack

- R
- Shiny
- tidyverse
- lubridate
- gt
- webshot2
- stringr

---

## Expected Data Structure

The application expects a CRM export CSV containing fields similar to:

| Column | Description |
|---|---|
| `Record Created Date` | Suspect creation date |
| `Date of Inquiry` | Inquiry/prospect date |
| `Application Start Date` | Application started |
| `Application Submit Date` | Application submitted |
| `Admitted Date` | Admission date |
| `Deposited Date` | Deposit date |
| `Active Major - Calculated` | Student major/program |
| `Active Term - Calculated` | Entry term |

The app automatically handles:

- ISO timestamps
- POSIXct dates
- Excel serial dates
- Multiple date formats
- Duplicate CRM export column suffixes

---

## Installation

Clone the repository:

```bash
git clone https://github.com/yourusername/gce-cumulative-funnel-dashboard.git
cd gce-cumulative-funnel-dashboard
```

Install required packages:

```r
install.packages(c(
  "shiny",
  "tidyverse",
  "lubridate",
  "stringr",
  "gt",
  "webshot2"
))
```

---

## Configuration

Update the CSV path in `app.R`:

```r
default_data_path <- "C:/Users/Todd/Dropbox/Daily Export/totalfunnelexport.csv"
```

---

## Run the App

```r
shiny::runApp()
```

Or launch directly from RStudio using:

> Run App

---

## Key Functionality

### Program Mapping Logic

Majors are automatically grouped into operational categories:

- Graduate programs
- Accelerated degree completion
- Continuing Studies
- Non-credit

Placeholder or malformed major values can be excluded automatically.

---

### Intelligent Date Parsing

The app includes robust handling for inconsistent CRM exports, including:

- `YYYY-MM-DD`
- `MM/DD/YYYY`
- POSIX timestamps
- Excel serial date values

---

### Exportable Reporting

Users can export:

- Program summary tables
- Major-level breakdowns

Available formats:

- CSV
- PNG

This supports quick leadership reporting and operational review workflows.

---

## Example Use Cases

### Enrollment Operations
Track funnel progression across the recruitment lifecycle.

### Cabinet Reporting
Generate polished YoY comparison tables for executive presentations.

### CRM Validation
Compare operational dashboards against Slate or CRM reporting.

### Program Analysis
Identify which programs are gaining or losing momentum across the funnel.

### Daily Monitoring
Use alongside automated daily exports for lightweight admissions intelligence.

---

## Design Philosophy

This dashboard emphasizes:

- Operational clarity
- Lightweight interactivity
- Publication-style data presentation
- Fast enrollment diagnostics
- Analyst-friendly reproducibility

The goal is to bridge institutional reporting with modern analytical UX patterns.

---

## Future Enhancements

Potential roadmap ideas:

- Funnel conversion rate visualization
- Historical trend charts
- Interactive sparkline columns
- Department-level drilldowns
- Automated scheduled reporting
- Quarto integration
- Posit Connect deployment
- Predictive yield modeling

---

## Author

Todd — Enrollment analytics and admissions strategy professional focused on modern higher education data systems, reporting automation, and data storytelling.

---

## License

MIT License

Free to adapt and extend for institutional analytics and enrollment reporting projects.
