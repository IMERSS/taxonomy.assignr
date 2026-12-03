# A mock of the taxon service's job API: each job finishes at its second poll
mock_service <- function(answer_name, details) {
  jobs <- list()
  submitted <- list()
  handler <- function(req) {
    path <- sub("^https://service.test/", "", req$url)
    # A request with a body is a POST
    if (!is.null(req$body) && path == "jobs") {
      body <- req$body$data
      id <- paste0("job", length(jobs) + 1)
      submitted[[id]] <<- body
      jobs[[id]] <<- 0
      httr2::response_json(202, body = list(job = list(id = id, status = "queued", total = length(body$names),
                                                       done = 0, apiRemaining = length(body$names), etaSeconds = 0)))
    } else {
      id <- sub("^jobs/", "", path)
      jobs[[id]] <<- jobs[[id]] + 1
      body <- submitted[[id]]
      if (jobs[[id]] < 2) {
        httr2::response_json(body = list(job = list(id = id, status = "running", total = length(body$names), done = 0,
                                                    apiRemaining = 1, etaSeconds = 0)))
      } else {
        names <- lapply(body$names, answer_name)
        ids <- unique(c(unlist(body$ids), unlist(lapply(names, function(name) name$id))))
        httr2::response_json(body = list(
          job = list(id = id, status = "done", total = length(body$names), done = length(body$names),
                     apiRemaining = 0, etaSeconds = 0),
          names = names,
          taxa = unname(Filter(Negate(is.null), lapply(ids, function(taxon) details[[taxon]])))
        ))
      }
    }
  }
  list(handler = handler, submitted = function() submitted)
}

test_that("names the dumps do not settle are assigned through the service", {
  dir <- withr_tempdir()
  dumps <- open_dumps(build_tiny_dumps(dir), check_days = Inf, quiet = TRUE)
  on.exit(close_dumps(dumps))
  detail <- function(id, name, rank, ancestry, common = NULL) {
    list(id = id, name = name, rank = rank, active = TRUE, ancestry = ancestry, commonName = common,
         iNaturalistTaxonImage = paste0("https://img.test/", id, ".jpg"))
  }
  base <- "48460/47126/211194/47163"
  details <- list(
    "48460" = detail("48460", "Life", "stateofmatter", ""),
    "47126" = detail("47126", "Plantae", "kingdom", "48460"),
    "211194" = detail("211194", "Tracheophyta", "phylum", "48460/47126"),
    "47163" = detail("47163", "Typhaceae", "family", "48460/47126/211194"),
    "47162" = detail("47162", "Typha", "genus", base),
    "62782" = detail("62782", "Typha latifolia", "species", paste0(base, "/47162"), "broadleaf cattail"),
    "62783" = detail("62783", "Typha oldname", "species", paste0(base, "/47162")),
    "99999" = detail("99999", "Typha novella", "species", paste0(base, "/47162"), "new cattail")
  )
  answer_name <- function(query) {
    if (query$name == "Typha oldname") {
      # A cached answer naming a taxon since gone inactive, until asked again
      if (isTRUE(query$refresh)) {
        list(id = "62782", name = "Typha latifolia", nameStatus = "unaccepted", phylumMatch = TRUE)
      } else {
        list(id = "62783", name = "Typha oldname", nameStatus = "accepted", phylumMatch = TRUE)
      }
    } else if (query$name == "Typha novella") {
      list(id = "99999", name = "Typha novella", nameStatus = "accepted", phylumMatch = TRUE)
    } else if (query$name == "Typha elongat") {
      list(id = "62782", name = "Typha latifolia", nameStatus = "invalid", phylumMatch = TRUE)
    } else {
      NULL
    }
  }
  mock <- mock_service(answer_name, details)
  httr2::local_mocked_responses(mock$handler)
  data <- data.frame(scientificName = c("Typha latifolia", "Typha oldname", "Typha novella", "Typha elongat", "Nothing"),
                     phylum = "Tracheophyta")
  pending <- start_assignment(data, "DwCA", dumps = dumps, service = "https://service.test", quiet = TRUE)
  expect_equal(nrow(pending$api_queries), 4)
  done <- finish_assignment(pending, dumps, poll_seconds = 0, quiet = TRUE)
  submitted <- mock$submitted()
  expect_equal(length(submitted), 2)
  expect_equal(submitted$job2$names[[1]]$refresh, TRUE)
  # A fuzzy ("invalid") match is taken where the dumps offer nothing better, as nameAssigner.js takes it
  expect_equal(done$assigned$iNaturalistTaxonId, c("62782", "62782", "99999", "62782", "0"))
  expect_equal(done$assigned$nameStatus, c("accepted", "unaccepted", "accepted", "invalid", "unknown"))
  # A taxon newer than the dumps takes its ranks from the details the service supplied
  expect_equal(done$assigned$genus, c("Typha", "Typha", "Typha", "Typha", NA))
  expect_equal(done$assigned$species, c("latifolia", "latifolia", "novella", "latifolia", NA))
  expect_true("99999" %in% done$taxa$id)
  expect_equal(done$taxa$commonName[done$taxa$id == "62782"], "broadleaf cattail")
  expect_equal(done$review$apiStatus, c("unaccepted", "accepted", "invalid", "none"))
})

test_that("a job the service no longer holds gives an informative error", {
  httr2::local_mocked_responses(function(req) httr2::response_json(404, body = list(error = "No such job")))
  expect_error(job_status("gone", "https://service.test"), "no longer holds job gone")
})

test_that("a job the service refuses is reported with its reason", {
  # A busy service (429, 503) is retried; a job too large is not
  httr2::local_mocked_responses(function(req) {
    httr2::response_json(413, body = list(error = "At most 5000 names may be looked up in one job"))
  })
  expect_error(submit_job(data.frame(name = "Typha", phylum = "Tracheophyta"), service = "https://service.test"),
               "At most 5000 names")
})
