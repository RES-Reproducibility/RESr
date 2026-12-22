# RESr

R helper package for the Data Editor workflow of the Royal Economic Society
journals: *The Economic Journal* (EJ) and *The Econometrics Journal* (EctJ).

RESr does three things:

1. **Sends the workflow emails** (to authors and replicators) through Gmail,
   using [`gmailr`](https://gmailr.r-lib.org/).
2. **Reads the tracking Google Sheets** and computes **replicator billing**.
3. **Makes the statistics figures** for the Data Editor reports.

Most of the time you do not call RESr directly. It is driven by the Julia
package [RES.jl](https://github.com/RES-Reproducibility/RES.jl), which tracks
papers, talks to Dropbox and calls RESr's email functions through
[RCall](https://github.com/JuliaInterop/RCall.jl). The billing and plotting
functions are used from R directly.

---

## Installation

### 1. Requirements

- R (≥ 4.1, for the native pipe `|>`)
- Access to the journal's Gmail account (`ejdataeditor@gmail.com` or
  `ectjdataeditor@gmail.com`) and its Google Cloud OAuth client file
- Access to the journal's Dropbox folders and Google Sheets

### 2. Install the package

RESr is not on CRAN. Clone it and install from the folder:

```bash
git clone https://github.com/RES-Reproducibility/RESr.git
cd RESr
```

```r
# from R, inside the RESr folder
install.packages(c("devtools", "gmailr", "stringi", "zoo"))  # not all listed in DESCRIPTION, see Known issues
devtools::install()          # installs RESr and the packages listed in DESCRIPTION
```

(`R CMD INSTALL .` from the shell works too, once the dependencies are installed.)

**RES.jl uses the R installation that RCall finds**, so install RESr into that
same R. If you have several R versions, check from Julia with
`using RCall; R"R.version.string"`.

### 3. Environment variables

RESr reads its machine-specific settings from environment variables. Put them in
`~/.Renviron` (R reads this file every time it starts, including R inside
Julia), then restart R / Julia:

```sh
# Dropbox root folders of each journal (the folders that contain
# EJ-2-submitted-replication-packages, EJ-3-replication-reports, ...)
R_DB_EJ="/path/to/Dropbox/EJ"
R_DB_EctJ="/path/to/Dropbox/EctJ"

# Google Cloud OAuth client JSON (a "Desktop app" client) for each Gmail account
R_GMAIL_EJ="/path/to/ej-gmail-oauth-client.json"
R_GMAIL_ECTJ="/path/to/ectj-gmail-oauth-client.json"

# Optional: where plot_all() writes its figures (default ~/git/EJData/reports)
RES_REPORTS_DIR="/path/to/reports"
```

Never commit the OAuth client files or tokens to this repository.

### 4. Authorise Gmail and Google Sheets (once per computer)

```r
RESr:::auth("EJ")     # or "EctJ"
```

This opens a browser. Sign in as the journal's Gmail account (not your personal
one) and allow sending and composing email. The token is cached (by `gargle`,
under `~/.cache/gargle`), so later sessions do not ask again. RES.jl calls
`RESr:::auth(journal)` automatically when it starts.

The first call that reads a Google Sheet (e.g. `read_ej(refresh = TRUE)`) asks
you to authorise `googlesheets4` in the same way. Use an account that can open
the tracking sheets.

### 5. Check that it works

```r
RESr:::testmail("EJ")     # sends a test email from the EJ account
```

Change the recipient in `testmail()` (in `R/gmail.R`) to your own address first.

---

## What is in the package

| File | Contents |
|---|---|
| `R/gmail.R` | Gmail authorisation, all workflow emails, email signatures, Dropbox path helpers |
| `R/gsheet.R` | Reading the tracking sheets, cleaning them, replicator billing |
| `R/plots.R` | Statistics figures for the Data Editor reports (`plot_all()` and helpers) |
| `R/theme.R` | RES colours and the shared `ggplot2` theme (`theme_res()`, `scale_colour_res()`, ...) |
| `R/zzz.R` | Package start-up hooks |
| `tests/testthat/` | Tests (they send real email, see below) |

### Workflow emails (`R/gmail.R`)

Every email exists twice, once per journal, named `ej_<action>` and
`ectj_<action>`. RES.jl picks the right one by building the name from the
journal (`"ej"` / `"ectj"`) and the action.

| Function | Sent to | When | Called from RES.jl by |
|---|---|---|---|
| `*_filerequest(first, address, address2, ms, url, draft = TRUE)` | author | asks for the replication package (Dropbox file-request link) | `flow_file_requests()` |
| `*_replicator_assignment(firstname, address, authorlast, ms, revision, back = FALSE, draft = FALSE, form = NULL)` | replicator | a package is assigned (`back = TRUE`: a new round of a paper they had). `form` = path of the pre-filled report form: it is attached and the replicator is asked to return `<case_id>-submission.zip` | `assign()`, `reassign()` |
| `*_randr(firstname, lastname, address, address2, ms, title, url, revision, attachment = TRUE)` | author | revise and resubmit, with the report PDF attached | `flow_rnrs()`, `quick_rnr()` |
| `*_g2g(firstname, lastname, address, address2, ms, revision, draft = FALSE)` | author | package accepted ("good to go") | `g2g()` |
| `*_zg2g(firstname, lastname, address, address2 = NULL, ms, revision)` | author | package accepted and published on Zenodo | `zg2g()` |
| `auth(journal)` | | Gmail authorisation for the session | `using RES` |
| `testmail(journal)` | you | test message | |

Notes:

- `draft = TRUE` creates a Gmail **draft** instead of sending, which is useful
  for checking an email before it goes out.
- `*_randr()` attaches `<DE-processed>/<Lastname>-<ms>-R<round>.pdf` and stops
  if that file is missing. `ej_db_processed()` / `ectj_db_processed()` give
  that folder.
- Paper identifiers follow `<Lastname>-<ms>-R<round>` (`ej_paper_number()`).
  The same convention is used for Dropbox folders and report file names.
- The Dropbox share links in the replicator emails point to folders that are
  shared with **invited people only**, so they are safe to keep in the code.
  New replicators must be invited to those Dropbox folders before their first
  assignment.

### Tracking sheets and billing (`R/gsheet.R`)

| Function | What it does |
|---|---|
| `read_ej(refresh = FALSE)`, `read_ectj(refresh = FALSE)` | Read the "List" tab of the tracking sheet. `refresh = TRUE` downloads it and saves a cached `.Rds` copy; `refresh = FALSE` reads the cache. |
| `read_replicators(refresh = FALSE)` | Reads the "Replicator-Availability" tab. |
| `clean_list(x, ndays, journal, hz_window)` | Turns a sheet into the paper / iteration tables used by the plots. |
| `billing(rate = 22, write = FALSE, refresh = FALSE)` | Quarterly hours and payments per replicator for both journals. `write = TRUE` writes the results to the billing sheet. |
| `billing_table_ej()`, `billing_table_ectj()` | Quarterly summary tables. |
| `view_bill()` | Opens the billing sheet in the browser. |

The sheet addresses are at the top of `R/gsheet.R` (`sheet_url()`,
`EctJsheet_url()`, `billing_url()`). They only work for accounts the sheets are
shared with.

### Figures (`R/plots.R`, `R/theme.R`)

```r
p <- RESr:::plot_all("EJ", refresh = TRUE, write = TRUE)
```

`plot_all()` reads the sheet, builds the tables with `clean_list()` and makes
all figures (processing times, iterations per paper, hours, data statements,
software used, rejection hazard). With `write = TRUE` it saves PNGs to
`$RES_REPORTS_DIR/<journal>/images/`. All figures use `theme_res()` and the RES
palette from `R/theme.R`, so change the look there, not in each plot.

---

## Editing the package

### The edit / test cycle

```r
devtools::load_all()     # load your edited code into the current R session
devtools::document()     # after changing roxygen comments: updates NAMESPACE and man/
devtools::install()      # install, so RES.jl (and new R sessions) use your changes
```

RES.jl loads RESr when Julia starts, so **restart Julia after
`devtools::install()`** for RES.jl to see your changes.

Most functions are not exported, so call them as `RESr:::name()`.

### Rules that keep RES.jl working

- **Keep email function names and argument order.** RES.jl calls them like
  `do.call("ej_replicator_assignment", list(name, email, lastname, ms, round,
  back = ..., draft = ...), envir = asNamespace("RESr"))`, i.e. by name and with
  positional arguments. If you rename a function or change, add or reorder its
  positional arguments, change the matching call in RES.jl's `src/workflow.jl`
  at the same time. New arguments are safest added at the end, with a default.
- **Change both journals.** Each email exists as `ej_*` and `ectj_*`. A wording
  or logic change usually needs to be made in both.
- **Test with drafts.** Call the function with `draft = TRUE` (where available)
  and look at the draft in the journal's Gmail before sending real emails.

### Things to change when the people change

- The signature and sign-off name: `ej_signature()`, `ectj_signature()`, and the
  sign-offs inside the email bodies in `R/gmail.R`.
- The recipient of `testmail()` / `ej_testmail()` / `ectj_testmail()`.
- The `From:` addresses (`gm_from(...)`) if the journal Gmail accounts change.
- Links in the emails (workflow website, report template, Google Sheets, Dropbox
  folders) when they move.

### Secrets

This repository is public. Do not commit OAuth client files, tokens, passwords,
or "anyone with the link" share links to folders that hold submitted packages
(they may contain confidential data). Machine-specific paths and credentials go
in `~/.Renviron` (see Installation).

### Tests

```r
devtools::test()
```

The tests in `tests/testthat/test-gmail.R` **create a real draft and send a real
email** from the authorised account, so run them only when that is intended.

---

## Known issues

These are known problems in the current code, listed so they don't surprise you:

1. **Cache paths are hard-coded.** `read_ej()`, `read_ectj()` and
   `read_replicators()` save and read their `.Rds` caches under
   `/media/dcc213/DCC-0004/Dropbox/...`. On any other computer, change these
   paths (ideally to `file.path(Sys.getenv("R_DB_EJ"), ...)`) before use.
2. **The start-up checks never run.** `R/zzz.R` defines `.onload` and
   `.onattach`, but R only calls `.onLoad` and `.onAttach` (capital L/A). So
   RESr does not warn when `R_DB_EJ` / `R_DB_EctJ` are missing. Paths are then
   silently wrong.
3. **`DESCRIPTION` is incomplete.** Title, description, author and licence are
   still template placeholders, and `gmailr`, `stringi` and `zoo` are used but
   not listed under `Imports`. That is why the installation step installs them
   by hand.
4. **`R/gsheet.R` calls `library()`** at the top. In a package this is
   ignored or misleading: use `pkg::fun()` or roxygen `@importFrom` instead.
5. **Tests send real email** (see Tests).

## Related repositories

- [RES.jl](https://github.com/RES-Reproducibility/RES.jl): the Julia workflow
  package that drives RESr.
- [EJ-report-template](https://github.com/RES-Reproducibility/EJ-report-template)
  and [EctJ-report-template](https://github.com/RES-Reproducibility/EctJ-report-template):
  the replicators' report templates.
