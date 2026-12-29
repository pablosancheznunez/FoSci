# FoSci <img src="man/figures/logo.svg" align="right" height="139" alt="FoSci logo" />

[![CI](https://github.com/pablosancheznunez/FoSci/actions/workflows/ci.yml/badge.svg)](https://github.com/pablosancheznunez/FoSci/actions/workflows/ci.yml)
[![License: MIT](https://img.shields.io/badge/license-MIT-7f1d2d.svg)](LICENSE)

**Forensic scientometrics in R: signals of trouble in the scientific record, kept apart from findings.**

FoSci examines articles, journals, citations, peer review, clinical trials, grants, institutions and public attention. It shows what looks odd, gives the numbers behind it and says how else it could be explained.

**[Website](https://pablosancheznunez.com/FoSci/)** | [Worked example](https://pablosancheznunez.com/FoSci/articles/worked-example.html) | [Results on real data](https://pablosancheznunez.com/FoSci/articles/real-data.html) | [Example report](https://pablosancheznunez.com/FoSci/example-report.html) | [Reference](https://pablosancheznunez.com/FoSci/reference/)

## Start

```r
# install.packages("remotes")
remotes::install_github("pablosancheznunez/FoSci")
library(FoSci)

x <- fs_simulate(seed = 1)     # a corpus with planted problems; no internet needed
# x <- fs_collect_openalex("primary_location.source.id:S72372694,publication_year:2022")

s <- fs_signals(x)             # every signal the corpus has data for
s[s$flagged %in% TRUE, ]
fs_converge(s)                 # works in which independent signals meet

# Or all that the text of one article allows:
fs_check_article("The groups differed, t(28) = 2.20, p = .001. ORCID: 0000-0002-1825-0098.")

case <- fs_case("Template titles", "Do these works share a common template?")
case <- fs_case_add_signals(case, fs_signal_title_templates(x))
fs_report(case, "case.html", corpus = x)
```

## Principles

| Level | Meaning | Who reaches it |
| --- | --- | --- |
| `signal` | One measure departs from what is usual | FoSci |
| `pattern` | Independent signals meet in the same work | FoSci |
| `documentary` | A cited document supports it | A person |
| `established` | An independent body has ruled | A person |

- **An anomaly is not misconduct.** Every signal carries its alternative explanations.
- **No rankings of people.** Signals about individuals only run with `include_individuals = TRUE`.
- **No accusations.** `fs_check_wording()` refuses them at the levels of signal and pattern.

## What it examines

| Area | Problem | Functions |
| --- | --- | --- |
| **Publications** | Paper mills | `fs_pm_screen()`, `fs_signal_title_templates()`, `fs_signal_shared_references()`, `fs_signal_contacts()`, `fs_converge()` |
|  | Misuse of generative AI | `fs_signal_ai_text()`, `fs_signal_excess_words()` |
|  | Tortured phrases | `fs_signal_tortured_phrases()` |
|  | Plagiarism | `fs_signal_text_overlap()`, `fs_compare_texts()` |
|  | Stealth corrections | `fs_signal_silent_changes()` |
|  | Missing declarations | `fs_trust_markers()`, `fs_signal_trust_markers()` |
| **Citations** | Citation cartels | `fs_signal_citation_stacking()`, `fs_signal_citation_rings()`, `fs_signal_author_citations()`, `fs_network()` |
|  | Sneaked references | `fs_signal_sneaked_references()` |
|  | Retracted works still in use | `fs_signal_retractions()`, `fs_link_retractions()`, `fs_signal_retracted_references()` |
|  | Fabricated references | `fs_check_references()` |
| **Journals** | Hijacked journals | `fs_signal_journal_identity()` |
|  | Special issues and mass publication | `fs_signal_source_growth()`, `fs_signal_review_times()` |
|  | Editorial favouritism | `fs_signal_endogeny()`, `fs_signal_boards()` |
| **Peer review** | Review mills | `fs_signal_reviews()`, `fs_compare_texts()`, `fs_signal_review_times()` |
| **Authors and institutions** | Gift, bought or inflated authorship | `fs_signal_productivity()`, `fs_signal_affiliations()`, `fs_network()` |
|  | Gaming of rankings | `fs_signal_institutions()`, `fs_signal_affiliations()` |
|  | False identities | `fs_check_identifiers()`, `fs_signal_contacts()` |
| **Data and images** | Image manipulation | `fs_check_images()`, `fs_check_regions()` |
|  | Data manipulation | `fs_check_means()`, `fs_check_sds()`, `fs_check_percentages()`, `fs_check_pvalues()`, `fs_check_digits()`, `fs_check_duplicates()`, `fs_check_baseline()` |
|  | Exploitation of open data | `fs_signal_open_data()` |
|  | Data and code that are not where they should be | `fs_check_links()`, `fs_extract_links()` |
| **Clinical trials** | Late registration, hidden results and switched outcomes | `fs_collect_trials()`, `fs_signal_trials()`, `fs_check_baseline()` |
| **Funding** | Grants cited by unrelated works | `fs_signal_awards()` |
| **Society** | Laundering of disinformation | `fs_trace_mentions()`, `fs_signal_retracted_references()` |
|  | Artificial attention | `fs_signal_attention()` |
|  | Patents, policies and news built on doubtful works | `fs_trace_mentions()` |

It does not cover irreproducible results, spliced or generated images, how much AI was used in one text, or plagiarism of works outside the corpus. `fs_threats()` gives the data that each function needs and its limits.

## How well it works

It finds changes in a whole literature. Given 5,000 random abstracts and no list of words, `fs_signal_excess_words()` picks the vocabulary of chatbots:

<img src="man/figures/words.svg" width="640" alt="Share of abstracts with nine words in 2021 and 2024: crucial goes from 2.0 to 6.9 percent, and underscores from 0.1 to 1.7 percent" />

It does not find most retracted articles. In 6,133 works of three journals, 35 % of them retracted, no signal in titles, abstracts or reference lists found even 1 % of the retracted ones. Of 14 articles retracted for duplicated images it flagged 2, and of 37 trials retracted with concerns about their data, none. **An absence of signals clears nobody, and a signal is only a reason to look.** The [results on real data](https://pablosancheznunez.com/FoSci/articles/real-data.html) have all the figures.

In simulated corpora with planted cases (40 seeds) the signals find every case and flag nothing else, which only shows that the code does what it says.

## Data

- OpenAlex: `fs_collect_openalex()`. Set `OPENALEX_API_KEY` for a larger budget.
- ClinicalTrials.gov: `fs_collect_trials()`.
- Retraction Watch database, distributed openly by Crossref: `fs_read_retraction_watch()`.
- PubMed for review dates, `fs_add_review_dates()`, and Europe PMC for full texts, `fs_add_full_text()`.
- Your own data, as the tables described in `fs_corpus()` and in each function.

The example files in `inst/extdata` are synthetic: all names, journals and DOIs are fictitious.

## Cite and contribute

`citation("FoSci")` gives the reference. Errors and ideas are welcome in [Issues](https://github.com/pablosancheznunez/FoSci/issues); please do not post accusations against people or journals there.
