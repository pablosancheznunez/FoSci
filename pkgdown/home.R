# Writes the home page of the website: the areas come from threats.csv and the
# figure from words.csv, so neither is copied by hand.
esc <- function(x) gsub(">", "&gt;", gsub("<", "&lt;", gsub("&", "&amp;", x, fixed = TRUE), fixed = TRUE), fixed = TRUE)
threats <- read.csv("inst/extdata/threats.csv")
# Functions documented together share a page.
pages <- unlist(lapply(list.files("man", "[.]Rd$", full.names = TRUE), function(f) {
  a <- sub("^.*[{](.*)[}].*$", "\\1", grep("^\\\\alias[{]", readLines(f, encoding = "UTF-8"), value = TRUE))
  stats::setNames(rep(sub("[.]Rd$", "", basename(f)), length(a)), a)
}))
functions <- function(x) {
  if (x == "none") return("Not covered")
  f <- strsplit(x, ", ", fixed = TRUE)[[1]]
  paste(sprintf('<a href="reference/%s.html"><code>%s</code></a>', pages[f], f), collapse = " ")
}
rows <- vapply(unique(threats$area), function(a) {
  t <- threats[threats$area == a, ]
  paste0('<section class="area"><h3>', esc(a), '</h3><dl>',
         paste0("<div><dt>", esc(t$threat), "</dt><dd>", vapply(t$functions, functions, ""), "</dd></div>", collapse = "\n"),
         "</dl></section>")
}, "")

words <- read.csv("pkgdown/words.csv")
words <- words[words$comparison == "2024 against 2021", ]
words <- words[order(-words$share), ]
bars <- paste0('<div class="w"><span>', words$word, '</span><i style="width:', round(words$earlier * 100 / 7, 1),
               '%" class="old"></i><i style="width:', round(words$share * 100 / 7, 1), '%" class="new"></i><b>',
               format(round(words$earlier, 1), nsmall = 1), ' % to ', trimws(format(round(words$share, 1), nsmall = 1)), " %</b></div>", collapse = "\n")

writeLines(enc2utf8(c('
<div class="hero">
<h1>Signals of trouble in the scientific record, kept apart from findings</h1>
<p>FoSci is an R package for forensic scientometrics. It examines articles, journals, peer review, trials, grants, institutions and public attention, shows what looks odd, and says how else it could be explained.</p>
</div>

<div class="scale" role="img" aria-label="Scale of evidence: signal and pattern are computed by FoSci; documentary and established need documents that a person adds.">
<div class="ticks"></div>
<ol>
<li><strong>Signal</strong>One measure departs from what is usual.</li>
<li><strong>Pattern</strong>Independent signals meet in the same work.</li>
<li><strong>Documentary</strong>A cited document supports it.</li>
<li><strong>Established</strong>An independent body has ruled.</li>
</ol>
<div class="reach"><span>As far as computing goes</span><span>Only a person with documents</span></div>
</div>

<div class="start">

``` r
remotes::install_github("pablosancheznunez/FoSci")
library(FoSci)

x <- fs_simulate(seed = 1)   # or fs_collect_openalex()
s <- fs_signals(x)           # all the signals the data allow
fs_converge(s)               # where independent ones meet

fs_check_article("The groups differed, t(28) = 2.20, p = .001.")  # one text
```

<p><a class="go" href="articles/worked-example.html">Follow the worked example</a> <a class="go plain" href="example-report.html">Open an example report</a></p>
</div>

<div class="finding">
<div>
<h2>The words that chatbots left behind</h2>
<p>We gave FoSci 5,000 abstracts drawn at random from OpenAlex, half from 2021 and half from 2024, and no list of suspicious words. These nine are the ones that spread.</p>
<p>The same test between 2019 and 2021 finds five others: covid, coronavirus, sars, cov and pandemic. It describes a literature and says nothing about any one author.</p>
<p><a href="articles/real-data.html">See what works on real data, and what does not</a></p>
</div>
<div class="words" role="img" aria-label="Share of abstracts with each word in 2021 and 2024">', bars, '
<p class="key"><i class="old"></i> 2021 <i class="new"></i> 2024, share of abstracts</p>
</div>
</div>

<h2>What it examines</h2>
<div class="areas">', rows, '</div>
<p class="limits">Each function states its limits: run <code>fs_threats()</code>. An absence of signals does not clear a journal, and a signal accuses nobody.</p>
')), "pkgdown/index.md", useBytes = TRUE)
