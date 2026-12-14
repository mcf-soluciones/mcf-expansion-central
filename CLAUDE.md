# MCF expansion central

An investment-analysis tool for opening a new laundromat (MCF Soluciones). Two versions of the same
calculator:

- **`app.R`**: a Shiny app (shinydashboard, shinyauthr login, FinCal, plotly), deployed to
  shinyapps.io as `mcfsoluciones/mcf-expansion-central`.
- **`docs/`**: a static JavaScript port (`index.html`, `js/calculations.js`, `js/charts.js`)
  published by GitHub Pages from `main` → mcf-soluciones.github.io/mcf-expansion-central.

How work is done here (issue → branch → merge, docs in every commit) is in
`.claude/rules/solo-workflow.md`, which loads automatically. There is no separate docs folder: this
file and the code comments are the docs (`docs/` is the website).

## Commands

| For | Run |
|---|---|
| Check the static site | `npx serve docs`, open it, and check the numbers against the Shiny app for the same inputs |
| Check the Shiny app | `Rscript -e 'shiny::runApp(".")'` (needs R and the packages loaded at the top of `app.R`) |

## Deploy

- **Static site:** merging into `main` publishes `docs/`. Confirm with
  `gh api repos/mcf-soluciones/mcf-expansion-central/pages/builds/latest --jq .status`.
- **Shiny app:** `rsconnect::deployApp()` with the account in `rsconnect/`; needs the owner's
  shinyapps.io token. Ask first.

## Cloud sessions

R is not preinstalled in cloud sessions; the cloud environment's setup script installs it. The
JavaScript version needs nothing.

## Guardrails

- **Both versions must give the same numbers.** A change to a calculation goes into `app.R` and
  `docs/js/calculations.js` together.
- `.Rhistory` is local; never commit it.

## Language

UI copy is Spanish (es-ES). Code comments, commits and issues are in English.
