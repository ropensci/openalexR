#' Get N-grams of works (deprecated)
#'
#' @description
#' `oa_ngrams()` is deprecated because OpenAlex no longer offers the n-grams
#' endpoint. Calling it emits a deprecation warning and returns a zero-row
#' tibble without making API requests. See
#' <https://developers.openalex.org/guides/deprecations> for details.
#'
#' @param works_identifier Character. OpenAlex ID(s) of "works" entities as item identifier(s).
#' These IDs start with "W". See more at <https://developers.openalex.org/api-reference/works>.
#' @param ... Unused.
#' @inheritParams oa_query
#'
#' @return A zero-row tibble with columns `id`, `doi`, `count`, and `ngrams`.
#' @export
#'
#' @examples
#' \dontrun{
#' oa_ngrams(c("W1963991285", "W1964141474"))
#' }
oa_ngrams <- function(
  works_identifier,
  ...,
  endpoint = "https://api.openalex.org",
  verbose = FALSE
) {
  .Deprecated(
    old = "oa_ngrams",
    package = "openalexR",
    msg = "oa_ngrams() is deprecated because OpenAlex no longer offers the n-grams endpoint."
  )

  tibble::tibble(
    id = character(0),
    doi = character(0),
    count = integer(0),
    ngrams = list()
  )
}
