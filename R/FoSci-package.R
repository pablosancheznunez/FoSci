#' FoSci: forensic scientometrics
#'
#' Finds signals in research records that may deserve a closer look, and keeps
#' them apart from findings. The workflow:
#'
#' 1. Build a corpus: [fs_collect_openalex()], [fs_normalise_openalex()] or
#'    [fs_corpus()] from your own tables; [fs_simulate()] for a benchmark with
#'    known outcomes.
#' 2. Compute signals: [fs_signals()] runs all those the corpus has data for.
#'    [fs_signal_productivity()] and [fs_signal_author_citations()] concern
#'    individuals and only run when asked explicitly.
#' 3. Check the numbers, images and references of single articles:
#'    [fs_check_article()], [fs_checks], [fs_check_images()],
#'    [fs_check_references()].
#' 4. Look beyond articles: [fs_signal_trials()], [fs_signal_awards()],
#'    [fs_signal_institutions()], [fs_signal_boards()], [fs_signal_reviews()],
#'    [fs_signal_attention()], [fs_check_identifiers()].
#' 5. See where independent signals coincide: [fs_converge()],
#'    [fs_pm_screen()], [fs_network()].
#' 6. Validate thresholds: [fs_validate()] against a benchmark.
#' 7. Document: [fs_case()], [fs_case_add()] and [fs_report()].
#'
#' [fs_threats()] lists what the package looks for and what it misses.
#'
#' # Principles
#'
#' * **An anomaly is not misconduct.** Every row carries an `evidence_level`
#'   from the shared metascience vocabulary: `signal`, `pattern`,
#'   `documentary` or `established`. Computations produce `signal`, or
#'   `pattern` when independent signals converge; nothing computed is ever
#'   `documentary` or `established`. Those levels require documents or
#'   findings of an independent body, added by a person in a case.
#' * Every signal lists its **alternative explanations**.
#' * **No rankings of people.** Results are ordered by unit identifier, never by
#'   score, and person-level signals need `include_individuals = TRUE`.
#' * Corpus baselines are only as good as the corpus: differences across
#'   fields, languages, regions and database coverage are a limitation of every
#'   signal.
#'
#' @keywords internal
"_PACKAGE"
