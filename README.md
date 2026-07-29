# Manuscript Reference Checker

A Shiny app for checking reference lists against the Crossref API. Paste a reference list, get back validation status for each citation. Useful for detecting hallucinated references in AI-assisted writing.

### Install & run

1. Clone the repo and open `crossref-check.Rproj` in RStudio
2. Install dependencies:
```r
install.packages(c("shiny", "DT", "rcrossref", "openxlsx", "shinyjs", "quarto", "tinytable"))
```
3. Add your email to the Crossref polite pool:
```r
usethis::edit_r_environ()
```
Add this line, save, and restart R:
```
CROSSREF_EMAIL=your@email.com
```
4. Run the app:
```r
shiny::runApp("app.R")
```

### Pasting your reference list

- Paste one reference per line — numbered lists are fine
- DOIs are extracted automatically in any common format: `doi:10.xxxx/xxx`, `https://doi.org/10.xxxx/xxx`, or a bare `10.xxxx/xxx`
- References without a DOI will be searched by author, title, and year
- Tick *Skip references without a DOI* to check only DOI-bearing references — faster for large lists

### How it works

- DOIs are extracted from each reference using a regex pattern based on [Crossref's own specification](https://www.crossref.org/blog/dois-and-matching-regular-expressions/)
- Each DOI is looked up directly via the [Crossref REST API](https://api.crossref.org) and confirmed against the returned record
- References without a DOI are searched by full citation text; the best match is returned with a relevance score — matches above 95 are flagged as possible matches, 80–95 as low confidence, below 80 as not verified
- **Incorrect DOI** is flagged when a cited DOI fails to resolve but a high-confidence text match exists — a common pattern in AI-hallucinated references

### Status key

| Status | Colour | Meaning |
|---|---|---|
| DOI valid | white | DOI resolved and confirmed |
| Possible text match | pale yellow | No DOI, text search score > 95 |
| Low confidence match | light orange | No DOI, text search score 80–95 |
| No DOI — not verified | light yellow | No DOI, nothing found |
| DOI not found | light red | DOI present but does not resolve |
| Incorrect DOI | red | DOI fails but paper found — possible hallucination |
| No DOI — skipped | grey | Skipped when fast mode enabled |
