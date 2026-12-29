# FoSci 0.3.0

Beyond articles:

* Clinical trials: `fs_collect_trials()` and `fs_signal_trials()` (late
  registration, unregistered outcomes, missing results), and
  `fs_check_baseline()` for baseline tables.
* Funding: `fs_signal_awards()`.
* Institutions: `fs_signal_institutions()`.
* Editors and peer review: `fs_signal_endogeny()`, `fs_signal_boards()` and
  `fs_signal_reviews()`.
* Public attention: `fs_signal_attention()`.
* Identifiers and links: `fs_check_identifiers()` (ORCID, ROR, ISSN, ISBN, DOI
  and ClinicalTrials.gov), `fs_check_links()` and `fs_extract_links()`.
* Literatures: `fs_signal_citation_rings()` finds rings of three or more
  journals, and `fs_signal_excess_words()` words that suddenly spread.
* `fs_threats()` has a column with the area of the research system.

Robustness:

* Text that is not UTF-8 is read as Latin-1 instead of stopping.
* Empty identifiers count as missing, and corpora without authors work.
* `fs_check_means()` keeps each mean with its `n` when some are missing.
* Wrong arguments and files give errors that say what is wrong, and errors of
  web services include their message.

# FoSci 0.2.0

New signals and checks:

* Texts: `fs_signal_text_overlap()`, `fs_compare_texts()`,
  `fs_signal_shared_references()`, `fs_signal_ai_text()`,
  `fs_signal_open_data()`, `fs_trust_markers()`, `fs_signal_trust_markers()`.
* Metadata: `fs_signal_journal_identity()`, `fs_signal_review_times()`,
  `fs_signal_source_growth()`, `fs_signal_affiliations()`,
  `fs_signal_contacts()`, `fs_signal_retracted_references()`,
  `fs_signal_sneaked_references()`, `fs_signal_silent_changes()` and, only on
  request, `fs_signal_author_citations()`.
* Numbers, images and references: `fs_check_means()`, `fs_check_pvalues()`,
  `fs_check_digits()`, `fs_check_duplicates()`, `fs_check_images()`,
  `fs_check_regions()`, `fs_check_references()`.
* `fs_converge()`, `fs_network()`, `fs_trace_mentions()` and `fs_threats()`.
* `fs_add_review_dates()` (PubMed) and `fs_add_full_text()` (Europe PMC).

Fixes:

* `fs_collect_openalex()` includes retracted works, which OpenAlex leaves out
  by default. Before, retraction rates of its corpora were always zero.
* `fs_collect_openalex()` respects `max_works`, and takes a random sample when
  there are more works.
* A unit without retractions is no longer flagged when the whole corpus has
  none.
* Numeric identifiers work; before, citations between works were lost.
* Citation stacking finds cited journals that do not cite, and does not judge
  self-citation with fewer than eight journals.
* Template titles are found in small corpora and in any script; short titles
  such as "Editorial" are not compared. `min_chars` replaces `max_df`.
* Tortured phrases match across line breaks and hyphens. The dictionary now
  has the phrases of the article it cites, and says which ones come from
  elsewhere.
* DOIs link with or without `https://doi.org/`, and empty DOIs do not link.
* Works with several notices show the retraction and all the reasons.
* Reports of corpora without signals, and cases whose evidence quotes words
  such as "fake", no longer fail.
* `fs_validate()` gives missing values, not zero recall, for signals that were
  not computed.

# FoSci 0.1.0

* First release (prototype): corpus from OpenAlex or own tables; Retraction
  Watch linking; signals for retractions, citation stacking, template titles,
  tortured phrases and (opt-in) individual productivity; paper mill screen;
  simulated benchmark with known outcomes and `fs_validate()`; cases with
  evidence levels and wording checks; HTML reports.
