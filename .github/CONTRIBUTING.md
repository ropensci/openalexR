# Contributing to openalexR

Thanks for considering a contribution to openalexR! Bug reports, reproducible
examples, documentation improvements, and code changes are all welcome.
For more ways to get involved, see the
[rOpenSci Community Contributing Guide](https://contributing.ropensci.org/).

## Using generative AI

You’re welcome to use AI tools to help with a contribution. If you use them
to draft code, tests, documentation, or the PR description, briefly explain
what they helped with and what you checked yourself.

You’re responsible for the changes you submit. Read the full diff, run the
relevant tests or examples, and flag anything you couldn’t verify. For example,
if you couldn’t run an article without an OpenAlex API key, tell us which
examples you checked and where you need help.

Please be ready to explain your choices and respond to review feedback.
If you’re unsure how to fix a bug, an issue with a reproducible example is
a valuable contribution on its own. To protect review time, maintainers may
close bulk or automated submissions that leave the work of understanding
and verifying the proposed changes to reviewers.

## Fixing typos

You can fix typos, spelling mistakes, or grammatical errors in the documentation directly using the GitHub web interface, as long as the changes are made in the _source_ file. 
This generally means you'll need to edit [roxygen2 comments](https://roxygen2.r-lib.org/articles/roxygen2.html) in an `.R`, not a `.Rd` file. 
You can find the `.R` file that generates the `.Rd` by reading the comment in the first line.

## Bigger changes

If you want to make a bigger change, it's a good idea to first file an issue and make sure someone from the team agrees that it’s needed. 
If you’ve found a bug, please file an issue that illustrates the bug with a minimal 
[reprex](https://www.tidyverse.org/help/#reprex) (this will also help you write a unit test, if needed).

### Pull request process

*   Fork the package and clone onto your computer. If you haven't done this before, we recommend using `usethis::create_from_github("ropensci/openalexR", fork = TRUE)`.

*   Install all development dependencies with `devtools::install_dev_deps()`, and then make sure the package passes R CMD check by running `devtools::check()`. 
    If R CMD check doesn't pass cleanly, it's a good idea to ask for help before continuing. 
*   Create a Git branch for your pull request (PR). We recommend using `usethis::pr_init("brief-description-of-change")`.

*   Make your changes, commit to git, and then create a PR by running `usethis::pr_push()`, and following the prompts in your browser.
    The title of your PR should briefly describe the change.
    Explain what changed, why, and how you checked it. Link any related issue
    with `Fixes #issue-number` if the PR resolves it or `Refs #issue-number` for a partial fix.

*  For user-facing changes, add a bullet to the top of `NEWS.md` (i.e. just below the first header). Follow the style described in <https://style.tidyverse.org/news.html>.

### Code style

*   New code should follow the tidyverse [style guide](https://style.tidyverse.org). 
    You can use the [styler](https://CRAN.R-project.org/package=styler) package to apply these styles, but please don't restyle code that has nothing to do with your PR.

*  We use [roxygen2](https://cran.r-project.org/package=roxygen2), with [Markdown syntax](https://cran.r-project.org/web/packages/roxygen2/vignettes/rd-formatting.html), for documentation.

*  We use [testthat](https://cran.r-project.org/package=testthat) for unit tests.
   Contributions with test cases included are easier to accept.

## Code of Conduct

Please note that the openalexR project is released with a
[Contributor Code of Conduct](https://ropensci.org/code-of-conduct/). 
By contributing to this project you agree to abide by its terms.

## Editing the pkgdown articles

The articles under `vignettes/articles/` are **precomputed**. Each one is
generated from a `.Rmd.orig` source, and both files are committed.

This is because <https://docs.ropensci.org/openalexR> is built by r-universe,
which cannot hold per-package secrets and therefore has no OpenAlex API key.
Live `oa_fetch()` calls there get rate-limited (HTTP 429), which used to break
the whole docs build (ropensci/openalexR#368).

So: **never edit `vignettes/articles/*.Rmd` directly.** Edit the matching
`.Rmd.orig`, then regenerate:

```sh
Rscript data-raw/precompute-articles.R                 # all articles
Rscript data-raw/precompute-articles.R institution     # just one
```

You need `openalexR.apikey` set (the script refuses to run otherwise, so that
rate-limited output never gets committed).

The canonical renderer is the `precompute-articles` GitHub Action, which runs
monthly and on `workflow_dispatch` and opens a PR when the output changes.
Prefer it for anything touching `institution.Rmd`, since PNGs rendered on macOS
and on Linux differ even when the data is identical.

Chunks that produce figures should be **named**, so the generated filename under
`vignettes/articles/figure/` is stable.
