# Writes the example report that the website links to. The corpus is simulated.
library(FoSci)
x <- fs_simulate(seed = 1)
case <- fs_case("Template titles in journals S5 and S6 (simulated example)", "Do these works share a common template?")
case <- fs_case_add_signals(case, fs_signal_title_templates(x))
case <- fs_case_add_signals(case, fs_signal_tortured_phrases(x))
case <- fs_case_add(case, "W9001", "The publisher retracted this article and gave paper mill as the reason.",
                    "established", source = "https://doi.org/10.9999/notice.1")
dir.create("pkgdown/assets", showWarnings = FALSE, recursive = TRUE)
fs_report(case, "pkgdown/assets/example-report.html", corpus = x)
