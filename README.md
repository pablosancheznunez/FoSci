# FoSci <img src="man/figures/logo.svg" align="right" height="139" alt="FoSci logo" />

Forensic scientometrics: signals in scientific publications that may deserve a closer look, kept apart from findings.

## Principles

- **An anomaly is not misconduct.** Every result carries an evidence level: `signal` → `pattern` → `documentary` → `established`. Computations produce `signal`, or `pattern` when independent signals converge on the same work. `documentary` and `established` need cited documents or the finding of an independent body, added by a person in a case.
- **Alternative explanations travel with every signal.**
- **No rankings of people.** Results are ordered by identifier, never by score; person-level signals need `include_individuals = TRUE`.
- Claims at signal and pattern level cannot be worded as accusations (`fs_check_wording()`).

## Use

```r
# From the folder that contains FoSci:
install.packages("FoSci", repos = NULL, type = "source")
library(FoSci)

fs_threats()                   # what it looks for, with what data, and what it misses

x <- fs_collect_openalex("primary_location.source.id:S72372694,publication_year:2022", max_works = 5000)
# or offline, with known outcomes:
x <- fs_simulate(seed = 1)

s <- fs_signals(x)             # every signal the corpus has data for
s[s$flagged %in% TRUE, ]
fs_converge(s)                 # works on which independent signals coincide

fs_validate(s, attr(x, "truth"))   # precision and recall against the planted cases

case <- fs_case("Template titles", "Do these works share a common template?")
case <- fs_case_add_signals(case, fs_signal_title_templates(x))
case <- fs_case_add(case, "W9001", "Retracted by the publisher, stated reason: paper mill.",
                    "established", source = "https://doi.org/10.9999/notice.1")
fs_report(case, "case.html", corpus = x)
```

## What it covers

| Threat | Functions |
| --- | --- |
| Paper mills | `fs_pm_screen()`, `fs_signal_title_templates()`, `fs_signal_shared_references()`, `fs_signal_contacts()` |
| Retractions and their spread | `fs_signal_retractions()`, `fs_link_retractions()`, `fs_signal_retracted_references()` |
| Citation cartels | `fs_signal_citation_stacking()`, `fs_signal_author_citations()`, `fs_network()` |
| Hijacked journals | `fs_signal_journal_identity()` |
| Tortured phrases, plagiarism, review mills | `fs_signal_tortured_phrases()`, `fs_signal_text_overlap()`, `fs_compare_texts()` |
| Misuse of generative AI | `fs_signal_ai_text()` |
| Exploitation of open data | `fs_signal_open_data()` |
| Manipulated images | `fs_check_images()`, `fs_check_regions()` |
| Manipulated data | `fs_check_means()`, `fs_check_pvalues()`, `fs_check_digits()`, `fs_check_duplicates()` |
| Fabricated and sneaked references | `fs_check_references()`, `fs_signal_sneaked_references()` |
| Fast review, mass publication | `fs_signal_review_times()`, `fs_signal_source_growth()` |
| Missing declarations | `fs_signal_trust_markers()` |
| Stealth corrections | `fs_signal_silent_changes()` |
| Doubtful authorship | `fs_signal_affiliations()`, `fs_signal_productivity()` |
| Laundering of disinformation | `fs_trace_mentions()` |

It does not cover irreproducible results, spliced or generated images, how much AI was used in a text, or plagiarism of works outside the corpus. `fs_threats()` gives the limits of each function.

## How well it works

On **simulated** corpora with planted cases (40 seeds) every signal finds all cases and flags nothing else. That only shows that the code does what it says: the planted cases are clear.

On **real** publications the picture is different. We took all the works of three journals in 2021-2022 from OpenAlex (28 December 2026): 6,133 works, of which 2,150 (35 %) had been retracted, most of them in the mass retractions of one publisher. For the works each signal flagged with its default threshold:

| Signal | Works flagged | Of them, retracted | Retracted works found |
| --- | ---: | ---: | ---: |
| `title_templates` | 9 | 56 % | 0.2 % |
| `shared_references` | 37 | 41 % | 0.7 % |
| `open_data` | 3 | 67 % | 0.1 % |
| `text_overlap` | 4 | 0 % | 0 % |
| `affiliations` | 9 | 0 % | 0 % |
| `tortured_phrases` | 0 | | 0 % |

So titles, abstracts and reference lists reveal almost none of the works that were later retracted, and what they flag is retracted only somewhat more often than the rest, with too few works to be sure. **An absence of signals is not a clean bill of health, and a signal is only a reason to look.** Retraction is itself an imperfect reference: it is not proof of misconduct, and works without one may have problems.

## Data

- OpenAlex (`fs_collect_openalex()`, `fs_normalise_openalex()`); set `OPENALEX_API_KEY` for a larger budget.
- Retraction Watch database, distributed openly by Crossref (`fs_read_retraction_watch()`, `fs_link_retractions()`).
- PubMed for review dates (`fs_add_review_dates()`) and Europe PMC for full texts (`fs_add_full_text()`).
- Any other source mapped to the three corpus tables (`fs_corpus()`).
- Example files in `inst/extdata` are synthetic: all names, journals and DOIs are fictitious.

## License

MIT.
