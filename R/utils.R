`%||%` <- function(x, y) if (is.null(x)) y else x

replace_w_na <- function(x, y = NA) {
  lapply(x, `%||%`, y = y)
}

subs_na <- function(x, type, prefix = NULL) {
  if (length(x) == 0) {
    return(NA)
  }

  if (type == "identical") {
    return(x)
  }

  out <- switch(
    type,
    row_df = as.data.frame(replace_w_na(x)),
    flat = unlist(x),
    rbind_df = do.call(rbind.data.frame, lapply(x, replace_w_na))
  )

  if (!is.null(prefix)) {
    out <- prepend(out, prefix)
  }

  list(out)
}

prepend <- function(x, prefix = "") {
  names(x) <- paste(prefix, names(x), sep = "_")
  x
}

empty_list <- function(vars) {
  setNames(as.list(rep(NA, length(vars))), vars)
}

empty_df <- function(
  column_names = c(
    "id",
    "display_name",
    "ror",
    "country_code",
    "type",
    "lineage"
  )
) {
  setNames(
    data.frame(
      lapply(column_names, function(x) character(0)),
      stringsAsFactors = FALSE
    ),
    column_names
  )
}

append_flt <- function(x, pre = "from_publication_date", collapse = "|") {
  if (is.null(x)) {
    return(NULL)
  }

  if (length(x) > 1) {
    x <- paste(x, collapse = collapse)
  }
  paste0(pre, ":", x)
}

id_type <- function(identifier) {
  switch(
    toupper(substr(identifier, 1, 1)),
    W = "works",
    A = "authors",
    I = "institutions",
    C = "concepts",
    S = "sources",
    P = "publishers",
    `F` = "funders",
    `T` = "topics",
    NA
  )
}

oa_print <- function() {
  p <- as.integer(Sys.getenv("openalexR.print"))
  if (is.na(p)) {
    return(NULL)
  }
  p
}

asl <- function(z) {
  if (length(z) > 1) {
    return(z)
  }

  z_low <- tolower(z)
  if (z_low == "true" || z_low == "false") {
    return(z_low)
  } else {
    return(z)
  }
}

shorten_oaid <- function(id) {
  gsub("https://openalex.org/", "", id, fixed = TRUE)
}

shorten_orcid <- function(id) {
  gsub("https://orcid.org/", "", id, fixed = TRUE)
}

rbind_oa_ls <- function(list_df) {
  all_names <- unique(unlist(lapply(list_df, names)))
  do.call(
    rbind.data.frame,
    lapply(
      list_df,
      function(x) {
        tibble::as_tibble(c(
          x,
          sapply(
            setdiff(all_names, names(x)),
            function(y) NA
          )
        ))
      }
    )
  )
}

#' Get apikey from options
#' @return Character string. API key of the requester.
#' @keywords internal
#' @export
oa_apikey <- function() {
  apikey <- Sys.getenv("openalexR.apikey")
  if (apikey == "") {
    apikey <- getOption("openalexR.apikey", default = NULL)
  }
  apikey
}

# Sleep, factored out so tests can mock it: testthat refuses to mock functions
# in base packages, so the retry loop must not call Sys.sleep() directly.
oa_sleep <- function(seconds) {
  if (is.finite(seconds) && seconds > 0) {
    Sys.sleep(seconds)
  }
  invisible(NULL)
}

# Total attempts (not retries) for a transient failure.
oa_max_tries <- function() {
  n <- Sys.getenv("openalexR.max_tries")
  if (n == "") {
    n <- getOption("openalexR.max_tries", default = 3L)
  }
  n <- suppressWarnings(as.integer(n))
  if (is.na(n) || n < 1L) {
    return(3L)
  }
  min(n, 10L)
}

# Hard cap on any single backoff sleep, in seconds.
oa_max_wait <- function() {
  w <- Sys.getenv("openalexR.max_wait")
  if (w == "") {
    w <- getOption("openalexR.max_wait", default = 30)
  }
  w <- suppressWarnings(as.numeric(w))
  if (is.na(w) || w < 0) {
    return(30)
  }
  w
}

# Seconds to wait before attempt `try + 1`. Honors `Retry-After` when the API
# sends a usable value, otherwise deterministic exponential backoff
# (1s, 2s, 4s, ...). Always capped by `max_wait`.
oa_backoff <- function(try, res = NULL, max_wait = oa_max_wait()) {
  wait <- NA_real_
  if (!is.null(res)) {
    ra <- httr::headers(res)[["retry-after"]]
    if (!is.null(ra)) {
      ra <- suppressWarnings(as.numeric(ra))
      if (!is.na(ra) && ra >= 0) {
        wait <- ra
      }
    }
  }
  if (is.na(wait)) {
    wait <- 2^(try - 1)
  }
  min(wait, max_wait)
}


#' Build abstract from inverted index
#'
#' @param ab List. Inverted index of abstract.
#' @param build Logical. If TRUE, build the abstract.
#'
#' @return Character string. The abstract of the paper.
#' @keywords internal
abstract_build <- function(ab, build = TRUE) {
  if (is.null(ab) || !build) {
    return(NULL)
  }
  w <- rep(names(ab), lengths(ab))
  ind <- unlist(ab)
  if (is.null(ind)) {
    return("")
  }

  paste(w[order(ind)], collapse = " ", sep = "")
}

#' Process paper authorships
#'
#' @param authorships List. Authorships element of paper.
#'
#' @return List. A list of one data frame with the processed authors:
#' id, display_name, orcid, author_position, is_corresponding, affiliations,
#' affiliation_raw, and a contributor_roles list-column.
#' @keywords internal
process_paper_authors <- function(authorships) {
  if (is.null(authorships)) {
    return(NULL)
  }
  authors_ls <- lapply(authorships, function(l) {
    # Keep one row per authorship regardless of the number of observed ORCIDs.
    if ("observed_orcids" %in% names(l$author)) {
      l$author$observed_orcids <- list(l$author$observed_orcids)
    }
    l_author <- if (length(l$author)) {
      replace_w_na(l$author, NA_character_)
    } else {
      empty_list(names(l$author))
    }

    affiliation_raw <- if (length(l$raw_affiliation_strings)) {
      l$raw_affiliation_strings[[1]]
    } else {
      NA_character_
    }

    affs <- list(
      affiliations = process_affil(l$institutions),
      affiliation_raw = affiliation_raw
    )

    l$author_position <- l$author_position %||% NA_character_
    c(
      l_author,
      l[c("author_position", "is_corresponding")],
      affs,
      list(contributor_roles = list(l$contributor_roles %||% list()))
    )
  })

  list(rbind_oa_ls(authors_ls))
}


#' Process affiliations
#'
#' @param l_institution List. Nested elements include
#' id, display_name, ror, country_code, type, lineage
#'
#' @return Dataframe of with the following columns:
#' id, display_name, ror, country_code, type, lineage
#' @keywords internal
process_affil <- function(l_institution) {
  if (!length(l_institution)) {
    return(list(empty_df()))
  }
  l_inst <- lapply(l_institution, function(x) {
    x$lineage <- paste(x$lineage, collapse = ", ")
    x
  })
  subs_na(l_inst, "rbind_df")
}


#' Process topics
#'
#' @param entity List. One single work or author to process.
#' @param extra Character. Either "score" (work) or "count" (author).
#'
#' @return List. A list of one tibble with the processed topics.
#' @keywords internal
#'
process_topics <- function(entity, extra) {
  topics <- entity$topics
  if (is.null(topics)) {
    return(NULL)
  }
  topics_ls <- lapply(seq_along(topics), function(i) {
    topic <- topics[[i]]
    relev <- c(
      # Hoist fields for the topic entity
      list(topic = topic[c("id", "display_name")]),
      # Keep info about other entities as-is
      topic[vapply(topic, is.list, logical(1))]
    )
    relev_df <- subs_na(relev, "rbind_df")[[1]]
    relev_df$type <- rownames(relev_df)
    cbind(i = i, topic[extra], relev_df)
  })
  topics_df <- do.call(rbind.data.frame, topics_ls)
  list(topics = list(tibble::as_tibble(topics_df)))
}

# OpenAlex retired the polite pool in February 2026 and now ignores `mailto`.
# The argument is kept (rather than removed) because `oa_fetch()` collects
# filters through `...`, so dropping it would silently turn `mailto = ` into a
# bogus filter instead of an error.
warn_mailto_deprecated <- function(mailto) {
  if (is.null(mailto)) {
    return(invisible(NULL))
  }
  cli::cli_warn(
    c(
      "!" = "The {.arg mailto} argument is deprecated and ignored.",
      "i" = "OpenAlex retired the polite pool in February 2026 and now requires
             an API key. Set one with {.code options(openalexR.apikey = )}."
    ),
    class = "openalexR_mailto_deprecated",
    .frequency = "regularly",
    .frequency_id = "openalexR_mailto_deprecated"
  )
  invisible(NULL)
}
