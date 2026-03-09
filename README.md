# PRISMA-P Protocol Draft Generator

A Shiny web app for creating systematic review & meta-analysis protocols
compliant with the PRISMA-P guideline.

## Repository Structure

```
prisma-protocol-generator/
├── app.R           # Main app (single-file MVP)
├── www/
│   └── style.css   # Stylesheet
└── README.md
```

## Running Locally

### Prerequisites

```r
install.packages(c("shiny", "glue", "jsonlite"))
```

### Run

```r
shiny::runApp("path/to/prisma-protocol-generator")
```

Or from inside the directory:

```r
shiny::runApp()
```

## Exporting with shinylive

### Prerequisites

```r
install.packages("shinylive")
```

### Export

Run from the **parent directory** of `prisma-protocol-generator`:

```r
shinylive::export("prisma-protocol-generator", "site")
```

This creates a `site/` folder with static files.

### Preview locally

```r
httpuv::runStaticServer("site")
```

### Deploy to GitHub Pages

1. Push the `site/` folder contents to the `gh-pages` branch of your repo
2. Enable GitHub Pages in repo Settings → Pages → source: `gh-pages` branch

Or use the `gh-pages` npm package:

```bash
npx gh-pages -d site
```

## Features (MVP)

- Step-by-step wizard (5 steps)
- PICOT input with live review question preview
- External search links (PubMed, PROSPERO, OSF)
- Multiple author management
- Database selection
- Protocol preview in Markdown
- Download as `.md` file
- Save/load session as JSON

## Planned Features (Post-MVP)

- Eligibility criteria builder
- Outcome prioritization
- Meta-analysis planning section
- Risk of bias (RoB 2)
- GRADE evidence certainty
- Search strategy validation
