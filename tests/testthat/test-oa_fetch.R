test_that("Invalid filter errors out", {
  skip_on_cran()

  # open_alex is not a valid filter
  query_url <- paste0(
    "https://api.openalex.org/authors?",
    "filter=open_alex%3AA5069892096%7CA5023888391"
  )

  expect_error(oa_request(query_url))
})

test_that("oa_request returns list", {
  skip_on_cran()

  query_url <- paste0(
    "https://api.openalex.org/authors?",
    "filter=openalex%3AA5069892096%7CA5023888391"
  )

  expect_type(oa_request(query_url), "list")
})

test_that("oa_request gives messages for unexpected input", {
  skip_on_cran()

  query_url <- paste0(
    "https://api.openalex.org/authors?",
    "filter=openalex%3AA5048491430%7CA5023888391"
  )
  expect_message(oa_request(query_url, verbose = TRUE))
})

test_that("the deprecated mailto argument warns and is not sent", {
  sent <- NULL
  local_mocked_bindings(
    api_request = function(query_url, ua, query, ..., parse = TRUE) {
      sent <<- query
      if (parse) list() else "{}"
    }
  )

  expect_warning(
    suppressWarnings(
      oa_request("https://api.openalex.org/works", mailto = "a@b.com"),
      classes = "openalexR_empty_response"
    ),
    class = "openalexR_mailto_deprecated"
  )
  expect_false("mailto" %in% names(sent))
})

test_that("oa_fetch works for multiple works", {
  skip_on_cran()

  work_ids <- c("W2741809807", "W3046863325")
  multi_works <- oa_fetch(
    identifier = work_ids,
    output = "dataframe"
  )

  expect_equal(
    sort(multi_works$id),
    paste0("https://openalex.org/", sort(work_ids))
  )

  expect_true("affiliation_raw" %in% names(multi_works$authorships[[1]]))

  # warn about truncated authors
  # TODO Ignore for now
  # is_authors_truncated is no longer an exported field in the returned json
  # Sys.sleep(1 / 10)
  # expect_warning(oa_fetch(identifier = c("W4381194940", "W4386241859")))

  Sys.sleep(1 / 10)
  filtered_works <- oa_fetch(
    entity = "w",
    publication_date = "2020-08-01",
    cited_by_count = ">1000",
    options = oa_options(paging = "page", pages = 1)
  )
  expect_s3_class(filtered_works, "data.frame")

  expect_warning(oa_fetch(doi = "123"))
})

test_that("oa_fetch options$select works", {
  skip_on_cran()

  x <- oa_fetch(
    entity = "works",
    doi = c(
      "10.1371/journal.pone.0266781",
      "10.1371/journal.pone.0267149"
    ),
    options = list(select = c("doi", "id", "cited_by_count", "type"))
  )
  expect_equal(
    dim(x),
    c(2, 4)
  )
})

test_that("oa_fetch accepts oa_options() equivalently to a plain list", {
  skip_on_cran()

  doi <- c("10.1371/journal.pone.0266781", "10.1371/journal.pone.0267149")
  from_options <- oa_fetch(
    entity = "works",
    doi = doi,
    options = oa_options(select = c("doi", "id", "cited_by_count", "type"))
  )
  Sys.sleep(1 / 10)
  from_list <- oa_fetch(
    entity = "works",
    doi = doi,
    options = list(select = c("doi", "id", "cited_by_count", "type"))
  )
  expect_equal(dim(from_options), dim(from_list))
  expect_equal(sort(from_options$id), sort(from_list$id))
})

test_that("top-level paging args are deprecated but still work", {
  skip_on_cran()

  expect_warning(
    x <- oa_fetch(
      entity = "works",
      doi = c(
        "10.1371/journal.pone.0266781",
        "10.1371/journal.pone.0267149"
      ),
      per_page = 50
    ),
    "deprecated"
  )
  expect_s3_class(x, "data.frame")
})

test_that("Error when input entity can't be matched", {
  skip_on_cran()

  expect_error(
    oa_fetch(
      entity = "wa",
      publication_date = "2020-08-01",
      cited_by_count = ">1000"
    )
  )

  Sys.sleep(1 / 10)
  expect_error(
    oa_fetch(
      entity = "insta",
      display_name.search = "University of Florida"
    )
  )
})

test_that("oa_fetch instutitions binds associated_institutions correctly", {
  skip_on_cran()
  Sys.sleep(1 / 10)
  inst <- oa_fetch(identifier = "I1292875679")
  expect_true(ncol(inst$associated_institutions[[1]]) >= 6)
})

test_that("oa_fetch sample works", {
  skip_on_cran()
  Sys.sleep(1 / 10)
  random2021 <- oa_fetch(
    "works",
    publication_year = 2021,
    options = list(sample = 20)
  )
  Sys.sleep(1 / 10)
  random10 <- oa_fetch(
    "works",
    options = list(sample = 10, seed = 1)
  )

  expect_equal(nrow(random2021), 20)
  expect_equal(nrow(random10), 10)
})


test_that("search works with sampling", {
  skip_on_cran()

  w <- oa_fetch("works", search = "open science", options = list(sample = 5))
  expect_equal(nrow(w), 5)
})

test_that("oa_fetch authors can deal with NA institutions", {
  skip_on_cran()

  Sys.sleep(1 / 10)
  expect_s3_class(
    oa_fetch(
      entity = "authors",
      orcid = "0000-0001-7482-0480"
    ),
    "data.frame"
  )
  Sys.sleep(1 / 10)
  expect_type(
    oa_fetch(
      entity = "authors",
      orcid = "0000-0001-7482-0480",
      output = "list"
    ),
    "list"
  )
})

test_that("oa_fetch can combine (OR) more than 50 DOIs in a filter", {
  skip_on_cran()

  valid_dois <- c(
    "https://doi.org/10.1016/j.jbusres.2021.04.070",
    "https://doi.org/10.1016/j.jbusres.2020.06.057",
    "https://doi.org/10.1016/j.jbusres.2019.10.039",
    "https://doi.org/10.3145/epi.2020.ene.03",
    "https://doi.org/10.1111/ijcs.12605",
    "https://doi.org/10.7759/cureus.7357",
    "https://doi.org/10.1080/00207543.2020.1717011",
    "https://doi.org/10.1016/j.psep.2019.11.014",
    "https://doi.org/10.1016/j.jbusres.2019.11.025",
    "https://doi.org/10.3390/land9010028",
    "https://doi.org/10.1016/j.scitotenv.2020.136776",
    "https://doi.org/10.21037/atm-20-4235",
    "https://doi.org/10.1007/s11625-020-00833-7",
    "https://doi.org/10.1016/j.chb.2019.106177",
    "https://doi.org/10.1016/j.jclepro.2020.120988",
    "https://doi.org/10.1016/j.tmaid.2020.101566",
    "https://doi.org/10.1080/00207543.2019.1671625",
    "https://doi.org/10.2196/18228",
    "https://doi.org/10.1007/s10462-018-9652-0",
    "https://doi.org/10.1016/j.jclepro.2020.122679",
    "https://doi.org/10.1016/j.jhazmat.2020.123110",
    "https://doi.org/10.3390/molecules25153406",
    "https://doi.org/10.1186/s12879-020-05293-z",
    "https://doi.org/10.1186/s12992-020-00651-7",
    "https://doi.org/10.1007/s11205-020-02281-3",
    "https://doi.org/10.3390/su12219132",
    "https://doi.org/10.1016/j.jclepro.2019.119908",
    "https://doi.org/10.1108/tqm-10-2019-0243",
    "https://doi.org/10.3390/geosciences10100379",
    "https://doi.org/10.1016/j.jbusres.2021.07.015",
    "https://doi.org/10.5530/jscires.8.3.32",
    "https://doi.org/10.1016/j.ijpe.2020.107868",
    "https://doi.org/10.26355/eurrev_202003_20712",
    "https://doi.org/10.1016/j.wneu.2020.01.171",
    "https://doi.org/10.1016/j.jclepro.2020.121503",
    "https://doi.org/10.3389/fpubh.2020.00477",
    "https://doi.org/10.1016/j.jclepro.2020.124132",
    "https://doi.org/10.1016/j.apenergy.2020.114753",
    "https://doi.org/10.1016/j.landusepol.2020.104787",
    "https://doi.org/10.1007/s11192-020-03590-7",
    "https://doi.org/10.1016/j.chemosphere.2019.124627",
    "https://doi.org/10.1016/j.ijhm.2019.102387",
    "https://doi.org/10.1016/j.techfore.2020.119963",
    "https://doi.org/10.21037/atm.2020.04.26",
    "https://doi.org/10.1016/j.jbef.2021.100577",
    "https://doi.org/10.1111/hir.12295",
    "https://doi.org/10.21873/invivo.11951",
    "https://doi.org/10.1007/s11356-021-13094-3",
    "https://doi.org/10.1016/j.coesh.2019.10.008",
    "https://doi.org/10.1016/j.net.2020.08.005",
    "https://doi.org/10.1016/j.iot.2020.100318"
  )
  Sys.sleep(1 / 10)
  many_doi_results <- oa_fetch(entity = "works", doi = valid_dois)

  expect_s3_class(
    many_doi_results,
    "data.frame"
  )

  expect_true(nrow(many_doi_results) >= length(valid_dois) - 5)

  # We don't do more requests than intended. Here, we are between 50 and 100, so
  # we expect 2 requests.
  hits <- 0L
  with_mocked_bindings(
    oa_request = function(...) {
      hits <<- hits + 1L
      # Returning list() allows us to benefit from the early return in oa_fetch
      # and avoid errors in post-processing since we don't care about the actual
      # data here.
      return(list())
    },
    {
      oa_fetch(entity = "works", doi = valid_dois)
    }
  )
  expect_identical(hits, 2L)
})

test_that("oa_fetch errors when more than one filter has over 50 values", {
  expect_error(
    oa_fetch(
      entity = "works",
      doi = paste0("10.1234/", seq_len(51)),
      openalex = paste0("W", seq_len(51))
    ),
    "Only one filter can have more than 50 values"
  )
})

test_that("oa_fetch can combine (OR) more than 50 ORCIDs in a filter", {
  skip_on_cran()

  valid_orcids <- c(
    "https://orcid.org/0000-0002-8525-3159",
    "https://orcid.org/0000-0001-7641-0637",
    "https://orcid.org/0000-0002-6465-982X",
    "https://orcid.org/0000-0002-8270-3134",
    "https://orcid.org/0000-0001-9336-6543",
    "https://orcid.org/0000-0002-3012-7446",
    "https://orcid.org/0000-0001-6428-8611",
    "https://orcid.org/0000-0002-4951-4526",
    "https://orcid.org/0000-0002-6354-3913",
    "https://orcid.org/0000-0001-7523-7967",
    "https://orcid.org/0000-0002-3792-0818",
    "https://orcid.org/0000-0002-9412-2556",
    "https://orcid.org/0000-0002-4147-892X",
    "https://orcid.org/0000-0002-7060-8404",
    "https://orcid.org/0000-0001-9080-6267",
    "https://orcid.org/0000-0001-5129-940X",
    "https://orcid.org/0000-0002-7369-2058",
    "https://orcid.org/0000-0002-9460-5144",
    "https://orcid.org/0000-0002-8517-9411",
    "https://orcid.org/0000-0003-1345-9649",
    "https://orcid.org/0000-0003-3737-6565",
    "https://orcid.org/0000-0001-5882-1168",
    "https://orcid.org/0000-0001-9558-6099",
    "https://orcid.org/0000-0003-3421-5627",
    "https://orcid.org/0000-0003-2916-6402",
    "https://orcid.org/0000-0002-0811-6580",
    "https://orcid.org/0000-0001-6535-5492",
    "https://orcid.org/0000-0001-8934-7569",
    "https://orcid.org/0000-0002-1355-9175",
    "https://orcid.org/0000-0001-8693-5947",
    "https://orcid.org/0000-0003-4126-9244",
    "https://orcid.org/0000-0002-5015-1099",
    "https://orcid.org/0000-0001-8713-9213",
    "https://orcid.org/0000-0001-5035-5983",
    "https://orcid.org/0000-0002-2817-5377",
    "https://orcid.org/0000-0002-5935-7544",
    "https://orcid.org/0000-0001-9059-7442",
    "https://orcid.org/0000-0003-2796-9148",
    "https://orcid.org/0000-0002-5639-3128",
    "https://orcid.org/0000-0001-7327-0106",
    "https://orcid.org/0000-0002-7319-418X",
    "https://orcid.org/0000-0003-1759-1700",
    "https://orcid.org/0000-0003-4867-5149",
    "https://orcid.org/0000-0002-2622-0672",
    "https://orcid.org/0000-0003-1013-5809",
    "https://orcid.org/0000-0001-5200-1476",
    "https://orcid.org/0000-0001-9443-8123",
    "https://orcid.org/0000-0002-4180-2216",
    "https://orcid.org/0000-0003-1761-3180",
    "https://orcid.org/0000-0003-4886-7482",
    "https://orcid.org/0000-0001-6618-8542"
  )

  many_orcid_results <- oa_fetch(entity = "authors", orcid = valid_orcids)

  expect_s3_class(many_orcid_results, "data.frame")
  # https://orcid.org/0000-0002-4147-892X no longer corresponds to two openalex id
  expect_true(nrow(many_orcid_results) >= length(valid_orcids) - 5)
})

test_that("oa_random works", {
  skip_on_cran()

  random_works <- oa_random("works")
  expect_type(random_works, "list")
  expect_s3_class(random_works, "data.frame")
  expect_equal(nrow(random_works), 1)
})

test_that("oa_fetch other entities works", {
  skip_on_cran()

  random_authors <- oa_fetch(entity = "authors", options = list(sample = 20))
  random_sources <- oa_fetch(entity = "sources", options = list(sample = 20))
  random_concepts <- oa_fetch(entity = "concepts", options = list(sample = 20))
  random_institutions <- oa_fetch(
    entity = "institutions",
    options = list(sample = 20)
  )
  random_topics <- oa_fetch(entity = "topics", options = list(sample = 20))

  expect_equal(nrow(random_authors), 20)
  expect_equal(nrow(random_sources), 20)
  expect_equal(nrow(random_concepts), 20)
  expect_equal(nrow(random_institutions), 20)
  expect_equal(nrow(random_topics), 20)
})

test_that("paging works with sample", {
  skip_on_cran()

  w <- oa_fetch(
    "works",
    from_publication_date = Sys.Date() - 2,
    to_publication_date = Sys.Date(),
    options = list(sample = 50, seed = 1),
    per_page = 20
  )
  expect_equal(nrow(w), 50)
  expect_equal(sum(duplicated(w)), 0) # no duplicates
})

test_that("oa_fetch works for funders", {
  skip_on_cran()

  s <- oa_fetch("funders", country_code = "ca", cited_by_count = ">100000")
  expect_s3_class(s, "data.frame")
  expect_equal(ncol(s), 17)
  expect_true(nrow(s) > 1)
})

test_that("oa_fetch works for sources", {
  skip_on_cran()

  s <- oa_fetch(
    entity = "sources", search = "nature",
    options = oa_options(paging = "page")
  )
  expect_s3_class(s, "data.frame")
  expect_equal(ncol(s), 36)
  expect_true(nrow(s) > 200)
})

test_that("oa_fetch works for publishers", {
  skip_on_cran()

  s <- oa_fetch(
    entity = "publishers",
    country_codes = "ca",
    options = oa_options(paging = "page", pages = 1, per_page = 200)
  )
  expect_s3_class(s, "data.frame")
  expect_equal(ncol(s), 19)
  expect_true(nrow(s) > 100)
})

test_that("oa_fetch works with 1 identifier", {
  skip_on_cran()

  w <- oa_fetch(identifier = "W3127908559") # Work
  a <- oa_fetch(identifier = "A5103423779") # Author
  i <- oa_fetch(identifier = "I4200000001") # Institution
  f <- oa_fetch(identifier = "F4320332161") # Funder
  p <- oa_fetch(identifier = "P4310315671") # Publisher
  s <- oa_fetch(identifier = "S1983995261") # Source
  co <- oa_fetch(identifier = "C2522767166") # Concept

  expect_s3_class(w, "data.frame")
  expect_s3_class(a, "data.frame")
  expect_s3_class(i, "data.frame")
  expect_s3_class(f, "data.frame")
  expect_s3_class(p, "data.frame")
  expect_s3_class(s, "data.frame")
  expect_s3_class(co, "data.frame")

  expect_equal(nrow(w), 1)
  expect_true("study_designs" %in% names(w))
  expect_equal(dim(a), c(1, 15))
  expect_equal(dim(i), c(1, 23))
  expect_equal(dim(f), c(1, 17))
  expect_equal(dim(p), c(1, 19))
  expect_equal(dim(s), c(1, 35))
  expect_equal(dim(co), c(1, 14))
})

test_that("oa_fetch for identifiers works with options", {
  skip_on_cran()

  i <- oa_fetch(
    identifier = "I201448701",
    options = list(select = c("ids", "country_code"))
  )

  a <- oa_fetch(
    identifier = "A5023888391",
    options = list(select = c("display_name", "orcid", "cited_by_count"))
  )

  expect_equal(dim(i), c(1, 2))
  expect_equal(dim(a), c(1, 3))
})

# For some reason, OpenAlex are returning slightly different order of works
# depending on paging methods used probably due to some stochastic
# tie breaking method. Commenting out these 2 tests for now.

# test_that("different paging methods yield the same result", {
#   skip_on_cran()
#
#   w0 <- oa_fetch(
#     entity = "works",
#     title.search = c("bibliometric analysis", "science mapping"),
#     cited_by_count = ">50",
#     options = list(select = "id"),
#     from_publication_date = "2020-01-01",
#     to_publication_date = "2020-12-31",
#     verbose = TRUE
#   )
#
#   w24 <- oa_fetch(
#     entity = "works",
#     title.search = c("bibliometric analysis", "science mapping"),
#     cited_by_count = ">50",
#     options = list(select = "id"),
#     from_publication_date = "2020-01-01",
#     to_publication_date = "2020-12-31",
#     verbose = TRUE,
#     pages = c(2, 4:5),
#     per_page = 10
#   )
#
#   expect_equal(
#     sort(w0[c(11:20, 31:min(50, nrow(w0))), ]$id),
#     sort(w24$id)
#   )
#
# })
#
# test_that("pages works", {
#   skip_on_cran()
#
#   # The last 10 pages when per_page = 20
#   # should be the same as the 10 pages when fetching page 2
#   w1 <- oa_fetch(
#     title.search = "transformative change",
#     options = list(select = c("id", "display_name", "publication_date")),
#     pages = 1,
#     per_page = 20,
#     verbose = TRUE
#   )
#   w2 <- oa_fetch(
#     title.search = "transformative change",
#     options = list(select = c("id", "display_name", "publication_date")),
#     pages = 2,
#     per_page = 10,
#     verbose = TRUE
#   )
#   expect_equal(w1[11:20,], w2)
# })

test_that("work study design columns have a consistent order", {
  works <- list(
    list(id = "W1", study_designs = list(list(display_name = "Trial", id = "trial"))),
    list(id = "W2", study_designs = list(list(id = "trial", display_name = "Trial"))),
    list(id = "W3", study_designs = list()),
    list(id = "W4")
  )

  designs <- oa2df(works, "works", verbose = FALSE)$study_designs
  expect_named(designs[[1]], c("id", "display_name"))
  expect_identical(designs[[1]], designs[[2]])
  expect_true(is.na(designs[[3]]))
  expect_true(is.na(designs[[4]]))
})

test_that("output=raw works", {
  skip_on_cran()

  output_raw <- oa_fetch(
    entity = "works",
    search = "language",
    per_page = 2,
    options = list(sample = 5, seed = 1, per_page = 2),
    output = "raw"
  )

  # length and type checks
  expect_type(output_raw, "character")
  expect_length(output_raw, ceiling(5 / 2)) # length determined by pages
  raw_parsed <- lapply(output_raw, function(x) {
    jsonlite::fromJSON(x, simplifyVector = FALSE)$results
  })
  expect_equal(lengths(raw_parsed), c(2, 2, 1)) # num results in each page
  raw_parsed_flattened <- unlist(raw_parsed, recursive = FALSE)

  # equivalence check to tibble format
  expect_identical(
    works2df(raw_parsed_flattened),
    oa_fetch(
      entity = "works",
      search = "language",
      per_page = 2,
      options = list(sample = 5, seed = 1),
      output = "tibble"
    )
  )
})

test_that("oa_fetch returns list when count_only is TRUE", {
  skip_on_cran()

  x <- oa_fetch(
    "works",
    corresponding_institution_ids = "i18014758",
    type = c("types/article", "types/review"),
    primary_location.source.type = "source-types/journal",
    options = list(
      sort = "cited_by_count:desc",
      apc_sum = TRUE,
      cited_by_count_sum = TRUE
    ),
    count_only = TRUE
  )
  expect_type(x, "list")
  expect_gt(length(x), 7) # 8 but groups_count = NULL
  expect_true("apc_list_sum_usd" %in% names(x))
  expect_true("apc_paid_sum_usd" %in% names(x))
  expect_true("cited_by_count_sum" %in% names(x))
})

test_that("api_request handles request line too large error (400)", {
  mock_response <- list()
  class(mock_response) <- "response"

  with_mocked_bindings(
    "GET" = function(...) mock_response,
    "status_code" = function(res) 400,
    "content" = function(res, ...) {
      stop("Request line is too large")
    },
    .package = "httr",
    {
      expect_error(
        openalexR:::api_request(
          "https://api.openalex.org/works",
          httr::user_agent("test"),
          list()
        ),
        "HTTP status 400 Request Line is too large"
      )
    }
  )
})

test_that("api_request reports 429 Too Many Requests and returns empty", {
  mock_response <- structure(list(), class = "response")

  with_mocked_bindings(
    "GET" = function(...) mock_response,
    "status_code" = function(res) 429,
    .package = "httr",
    {
      expect_warning(
        res <- openalexR:::api_request(
          "https://api.openalex.org/works",
          httr::user_agent("test"),
          list(),
          max_tries = 1L
        ),
        class = "openalexR_429"
      )
      expect_identical(res, list())
    }
  )
})

test_that("api_request reports 503 Service Unavailable and suggests per_page", {
  mock_response <- structure(list(), class = "response")

  with_mocked_bindings(
    "GET" = function(...) mock_response,
    "status_code" = function(res) 503,
    "content" = function(res, ...) {
      "<html><head><title>503 Service Temporarily Unavailable</title></head></html>"
    },
    .package = "httr",
    {
      expect_warning(
        res <- openalexR:::api_request(
          "https://api.openalex.org/works",
          httr::user_agent("test"),
          list(),
          parse = FALSE,
          max_tries = 1L
        ),
        class = "openalexR_503"
      )
      expect_identical(res, "{}")
    }
  )
})

test_that("api_request aborts on a generic API error", {
  mock_response <- structure(list(), class = "response")

  with_mocked_bindings(
    "GET" = function(...) mock_response,
    "status_code" = function(res) 500L,
    "content" = function(res, ...) {
      '{"error":"Internal Server Error","message":"Response contains {missing_variable}"}'
    },
    .package = "httr",
    {
      expect_error(
        openalexR:::api_request(
          "https://api.openalex.org/works",
          httr::user_agent("test"),
          list(),
          parse = FALSE
        ),
        "Response contains {missing_variable}",
        fixed = TRUE
      )
    }
  )
})

test_that("api_request errors when a 200 response is not JSON", {
  mock_response <- structure(list(), class = "response")

  with_mocked_bindings(
    "GET" = function(...) mock_response,
    "status_code" = function(res) 200L,
    "content" = function(res, ...) "<html></html>",
    "http_type" = function(res) "text/html",
    .package = "httr",
    {
      expect_error(
        openalexR:::api_request(
          "https://api.openalex.org/works",
          httr::user_agent("test"),
          list(),
          parse = FALSE
        ),
        "did not return JSON"
      )
    }
  )
})

test_that("api_request extracts the 503 title when parse = TRUE", {
  mock_response <- structure(list(), class = "response")

  with_mocked_bindings(
    "GET" = function(...) mock_response,
    "status_code" = function(res) 503,
    "headers" = function(res) list(),
    "content" = function(res, ...) {
      "<html><head><title>503 Service Temporarily Unavailable</title></head></html>"
    },
    .package = "httr",
    {
      expect_warning(
        res <- openalexR:::api_request(
          "https://api.openalex.org/works",
          httr::user_agent("test"),
          list(),
          max_tries = 1L
        ),
        "Service Temporarily Unavailable"
      )
      expect_identical(res, list())
    }
  )
})

test_that("api_request retries a transient status and then succeeds", {
  mock_response <- structure(list(), class = "response")
  gets <- 0L
  sleeps <- numeric(0)

  local_mocked_bindings(
    oa_sleep = function(seconds) {
      sleeps <<- c(sleeps, seconds)
      invisible(NULL)
    }
  )

  with_mocked_bindings(
    "GET" = function(...) {
      gets <<- gets + 1L
      mock_response
    },
    "status_code" = function(res) if (gets < 2L) 429L else 200L,
    "headers" = function(res) list(),
    "content" = function(res, ...) '{"meta":{"count":0},"results":[]}',
    "http_type" = function(res) "application/json",
    .package = "httr",
    {
      res <- openalexR:::api_request(
        "https://api.openalex.org/works",
        httr::user_agent("test"),
        list()
      )
      expect_identical(res$meta$count, 0L)
    }
  )

  expect_identical(gets, 2L)
  expect_equal(sleeps, 1)
})

test_that("api_request gives up after max_tries and warns", {
  mock_response <- structure(list(), class = "response")
  gets <- 0L
  sleeps <- numeric(0)

  local_mocked_bindings(
    oa_sleep = function(seconds) {
      sleeps <<- c(sleeps, seconds)
      invisible(NULL)
    }
  )

  with_mocked_bindings(
    "GET" = function(...) {
      gets <<- gets + 1L
      mock_response
    },
    "status_code" = function(res) 429L,
    "headers" = function(res) list(),
    "content" = function(res, ...) "{}",
    .package = "httr",
    {
      expect_warning(
        res <- openalexR:::api_request(
          "https://api.openalex.org/works",
          httr::user_agent("test"),
          list(),
          max_tries = 3L
        ),
        class = "openalexR_http_warning"
      )
      expect_identical(res, list())
    }
  )

  expect_identical(gets, 3L)
  expect_equal(sleeps, c(1, 2))
})

test_that("api_request honors Retry-After, capped by openalexR.max_wait", {
  mock_response <- structure(list(), class = "response")
  sleeps <- numeric(0)

  local_mocked_bindings(
    oa_sleep = function(seconds) {
      sleeps <<- c(sleeps, seconds)
      invisible(NULL)
    }
  )

  retry_after <- function(value) {
    sleeps <<- numeric(0)
    with_mocked_bindings(
      "GET" = function(...) mock_response,
      "status_code" = function(res) 429L,
      "headers" = function(res) list("retry-after" = value),
      "content" = function(res, ...) "{}",
      .package = "httr",
      {
        suppressWarnings(openalexR:::api_request(
          "https://api.openalex.org/works",
          httr::user_agent("test"),
          list(),
          max_tries = 2L
        ))
      }
    )
    sleeps
  }

  expect_equal(retry_after("5"), 5)

  old <- options(openalexR.max_wait = 2)
  on.exit(options(old), add = TRUE)
  expect_equal(retry_after("9999"), 2)
})

test_that("oa_max_tries() and oa_max_wait() resolve env var, then option", {
  old <- options(openalexR.max_tries = 7L, openalexR.max_wait = 12)
  on.exit(options(old), add = TRUE)

  expect_identical(openalexR:::oa_max_tries(), 7L)
  expect_equal(openalexR:::oa_max_wait(), 12)

  Sys.setenv(openalexR.max_tries = "2", openalexR.max_wait = "3")
  on.exit(
    Sys.unsetenv(c("openalexR.max_tries", "openalexR.max_wait")),
    add = TRUE
  )
  expect_identical(openalexR:::oa_max_tries(), 2L)
  expect_equal(openalexR:::oa_max_wait(), 3)

  # Nonsense values fall back to the defaults, and max_tries is clamped.
  Sys.setenv(openalexR.max_tries = "abc", openalexR.max_wait = "-1")
  expect_identical(openalexR:::oa_max_tries(), 3L)
  expect_equal(openalexR:::oa_max_wait(), 30)

  Sys.setenv(openalexR.max_tries = "99")
  expect_identical(openalexR:::oa_max_tries(), 10L)
})

test_that("a single-entity response with no `meta` does not warn", {
  one_work <- '{"id":"https://openalex.org/W2741809807","display_name":"x"}'

  local_mocked_bindings(
    api_request = function(..., parse = TRUE) {
      if (parse) jsonlite::fromJSON(one_work, simplifyVector = FALSE) else
        one_work
    }
  )

  expect_no_warning(
    res <- openalexR:::oa_request("https://api.openalex.org/works/W2741809807")
  )
  expect_identical(res$id, "https://openalex.org/W2741809807")
})

test_that("oa_fetch keeps later chunks when an earlier chunk is empty", {
  calls <- 0L

  with_mocked_bindings(
    oa_request = function(...) {
      calls <<- calls + 1L
      if (calls == 1L) list() else list(list(id = "https://openalex.org/W1"))
    },
    {
      res <- oa_fetch(
        entity = "works",
        doi = paste0("10.1234/", seq_len(60)),
        output = "list"
      )
    }
  )

  expect_identical(calls, 2L)
  expect_length(res, 1L)
})
