# FoSci 0.5.0

Images, after trying the functions on the figures of retracted articles:

* `fs_check_images()` cuts figures into panels, leaves out text and graphs, and
  compares the fine detail of the panels at any displacement. It also finds
  partial overlaps. Arguments `min_similarity`, `min_strip` and `split` replace
  `max_distance`.
* Similar panels in line in one figure, which may be channels of one field, are
  reported but not flagged.
* `fs_check_regions()` only looks at photographs. Letters, axes, bars and
  patterns are no longer reported as copies.

The page of results on real data now says how many known cases these checks
find: few for images, and none for `fs_check_baseline()`.

# FoSci 0.4.1

* When the daily quota of OpenAlex is spent, the error says how to go on: with a
  free key in `OPENALEX_API_KEY`.

# FoSci 0.4.0

New:

* `fs_check_article()` runs on the text of one article all the checks that a
  text allows.
* `fs_check_sds()` finds impossible standard deviations (GRIMMER) and
  `fs_check_percentages()` impossible percentages.

Corrected after trying the signals on real records:

* `fs_signal_reviews()` leaves out the questions and declarations of review
  forms, which made 63 % of real reports look copied. Argument `form` adds
  other fixed texts.
* `fs_check_baseline()` allows for correlated variables, leaves out variables
  without variation and no longer flags tables that are ordinary if the
  deviations are standard errors.
* `fs_signal_boards()` flags journals whose board signs more than a quarter of
  the works, the limit of DOAJ, and not those above the other journals.
* `fs_signal_awards()` does not judge pieces of numbers or names of programmes,
  such as "H2020", and is four times faster.

Robustness:

* Results come in the same order on every computer, whatever its language.
* All functions check their arguments and explain what is wrong with them.
* When a web service fails, `fs_check_references()` leaves the reference without
  a verdict (before, a damaged answer counted as a reference that does not
  exist), and `fs_add_full_text()` keeps the texts it already has.
* `fs_simulate()` refuses more than 8,000 works; before, identifiers clashed.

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
