# Test file for rodano_api_communication.R
# Tests for get_extract and get_extract_resilient functions
#
# These are integration tests that connect to test.rodano.ch by default
# Set environment variables to customize:
#   RODANO_API_URL - API base URL (default: https://test.rodano.ch/api)
#   RODANO_EMAIL - User email for authentication
#   RODANO_PASSWORD - User password for authentication
#
# Test dataset is configured in config.R

library(testthat)

# Load test configuration
source("config.R")

# Helper to get authentication
get_test_auth <- function() {
  skip_on_cran()
  skip_if_offline()

  creds <- get_test_credentials()

  if (is.null(creds)) {
    skip("RODANO_EMAIL and RODANO_PASSWORD environment variables not set")
  }

  urlBase <- get_test_url()
  token <- get_connection_token(urlBase, email = creds$email, pwd = creds$pwd)
  auth <- create_authentication(list(Token = token))
  return(list(auth = auth, urlBase = urlBase))
}

# ============================================================================
# Unit tests for soft API failures
# ============================================================================

test_that("get_connected_user_dto returns NULL for an unsuccessful response", {
  api_base <- "mock-api"
  local_mocked_bindings(
    GET = function(...) list(status_code = 401),
    .package = "httr"
  )

  expect_warning(
    result <- get_connected_user_dto(api_base, NULL),
    "Connected user retrieval failed"
  )
  expect_null(result)
})

test_that("get_connected_user_dto returns the DTO for a successful response", {
  api_base <- "mock-api"
  local_mocked_bindings(
    GET = function(...) list(status_code = 200),
    content = function(...) list(name = "Test user"),
    .package = "httr"
  )

  result <- get_connected_user_dto(api_base, NULL)

  expect_equal(result$name, "Test user")
})

test_that("get_root_scopes returns NULL for an unsuccessful response", {
  api_base <- "mock-api"
  local_mocked_bindings(
    GET = function(...) list(status_code = 403),
    .package = "httr"
  )

  expect_warning(
    result <- get_root_scopes(api_base, NULL),
    "Root scopes retrieval failed"
  )
  expect_null(result)
})

test_that("get_root_scopes returns the scopes for a successful response", {
  api_base <- "mock-api"
  local_mocked_bindings(
    GET = function(...) list(status_code = 200),
    content = function(...) list(
      list(pk = 1, id = "ROOT"),
      list(pk = 2, id = "OTHER")
    ),
    .package = "httr"
  )

  result <- get_root_scopes(api_base, NULL)

  expect_length(result, 2)
  expect_equal(result[[1]]$id, "ROOT")
})

test_that("get_scopes sends optional filters and returns scopes", {
  api_base <- "mock-api"
  received_query <- NULL
  local_mocked_bindings(
    GET = function(url, config = NULL, query = NULL) {
      received_query <<- query
      list(status_code = 200)
    },
    content = function(...) list(list(pk = 1, id = "CENTER")),
    .package = "httr"
  )

  result <- get_scopes(
    api_base,
    NULL,
    feature = "EXPORT",
    scopeModelIds = c("COUNTRY", "CENTER")
  )

  expect_equal(received_query$feature, "EXPORT")
  expect_equal(
    unname(unlist(received_query[names(received_query) == "scopeModelIds"])),
    c("COUNTRY", "CENTER")
  )
  expect_false("right" %in% names(received_query))
  expect_equal(result[[1]]$id, "CENTER")
})

test_that("get_scopes returns NULL for an unsuccessful response", {
  api_base <- "mock-api"
  local_mocked_bindings(
    GET = function(...) list(status_code = 400),
    .package = "httr"
  )

  expect_warning(
    result <- get_scopes(api_base, NULL, right = "READ"),
    "Scopes retrieval failed"
  )
  expect_null(result)
})

test_that("get_available_parents uses the maintained me scopes endpoint", {
  received_arguments <- NULL
  local_mocked_bindings(
    get_config = function(...) {
      list(
        scopeModels = list(
          list(id = "PATIENT", parentIds = list("CENTER", "COHORT")),
          list(id = "CENTER", parentIds = list("COUNTRY"))
        )
      )
    },
    get_scopes = function(..., scopeModelIds) {
      received_arguments <<- list(...)
      received_arguments$scopeModelIds <<- unlist(scopeModelIds)
      list(
        list(pk = 10, modelId = "CENTER"),
        list(pk = 20, modelId = "COHORT")
      )
    },
    .package = "rodano"
  )

  result <- get_available_parents(
    "mock-api",
    NULL,
    childScopeModelId = "PATIENT",
    right = "READ",
    maxAttempts = 3
  )

  expect_equal(result, c(10L, 20L))
  expect_equal(received_arguments$rightEntity, "SCOPE_MODEL")
  expect_equal(received_arguments$rightId, "PATIENT")
  expect_equal(received_arguments$right, "READ")
  expect_equal(received_arguments$scopeModelIds, c("CENTER", "COHORT"))
  expect_equal(received_arguments$maxAttempts, 3)
})

test_that("get_extract returns NULL after retryable request failures", {
  api_base <- "mock-api"
  local_mocked_bindings(
    GET = function(...) list(status_code = 503),
    .package = "httr"
  )

  expect_warning(
    result <- get_extract(
      api_base,
      NULL,
      "TEST_DATASET",
      maxAttempts = 2
    ),
    "Extract retrieval failed"
  )
  expect_null(result)
})

# ============================================================================
# Tests for get_extract
# ============================================================================

test_that("get_extract retrieves data successfully", {
  conn <- get_test_auth()

  result <- tryCatch(
    get_extract(
      urlBase = conn$urlBase,
      auth = conn$auth,
      expName = get_test_dataset()
    ),
    error = function(e) {
      skip(paste("Could not retrieve extract:", e$message))
    }
  )

  expect_s3_class(result, "data.frame")
  expect_true(ncol(result) > 0)
})

test_that("get_extract works with includeModifDate parameter", {
  conn <- get_test_auth()

  result <- tryCatch(
    get_extract(
      urlBase = conn$urlBase,
      auth = conn$auth,
      expName = get_test_dataset(),
      includeModifDate = TRUE
    ),
    error = function(e) {
      skip(paste("Could not retrieve extract:", e$message))
    }
  )

  expect_s3_class(result, "data.frame")
})

test_that("get_extract returns NULL for an invalid dataset", {
  conn <- get_test_auth()

  expect_warning(
    result <- get_extract(
      urlBase = conn$urlBase,
      auth = conn$auth,
      expName = "NONEXISTENT_DATASET_XYZ123",
      maxAttempts = 1
    )
  )
  expect_null(result)
})

# ============================================================================
# Tests for get_extract_resilient
# ============================================================================

test_that("get_extract_resilient retrieves data successfully with default parameters", {
  conn <- get_test_auth()

  result <- tryCatch(
    get_extract_resilient(
      urlBase = conn$urlBase,
      auth = conn$auth,
      expName = get_test_big_dataset(),
      showProgress = FALSE # Disable progress bar for testing
    ),
    error = function(e) {
      skip(paste("Could not retrieve resilient extract:", e$message))
    }
  )

  expect_s3_class(result, "data.frame")
  expect_true(nrow(result) >= 0)
  expect_true(ncol(result) > 0)
})

test_that("get_extract_resilient works with includeModifDate parameter", {
  conn <- get_test_auth()

  result <- tryCatch(
    get_extract_resilient(
      urlBase = conn$urlBase,
      auth = conn$auth,
      expName = get_test_big_dataset(),
      includeModifDate = TRUE,
      showProgress = FALSE
    ),
    error = function(e) {
      skip(paste("Could not retrieve resilient extract:", e$message))
    }
  )

  expect_s3_class(result, "data.frame")
})

test_that("get_extract_resilient works with different childScopeModelId", {
  conn <- get_test_auth()

  # Try with different scope model ID
  result <- tryCatch(
    get_extract_resilient(
      urlBase = conn$urlBase,
      auth = conn$auth,
      expName = get_test_big_dataset(),
      childScopeModelId = "PATIENT",
      showProgress = FALSE
    ),
    error = function(e) {
      skip(paste("Could not retrieve resilient extract with custom scope model:", e$message))
    }
  )

  expect_s3_class(result, "data.frame")
})

test_that("get_extract_resilient continues on error when continueOnError=TRUE", {
  conn <- get_test_auth()

  # This test verifies that the function continues despite errors
  # We can't easily force an error on specific scopes in integration tests,
  # but we can verify the function completes successfully with continueOnError=TRUE
  result <- tryCatch(
    get_extract_resilient(
      urlBase = conn$urlBase,
      auth = conn$auth,
      expName = get_test_big_dataset(),
      continueOnError = TRUE,
      showProgress = FALSE
    ),
    error = function(e) {
      skip(paste("Could not retrieve resilient extract:", e$message))
    }
  )

  expect_s3_class(result, "data.frame")
})

test_that("get_extract_resilient returns combined data from multiple scopes", {
  conn <- get_test_auth()

  result <- tryCatch(
    get_extract_resilient(
      urlBase = conn$urlBase,
      auth = conn$auth,
      expName = get_test_big_dataset(),
      showProgress = FALSE
    ),
    error = function(e) {
      skip(paste("Could not retrieve resilient extract:", e$message))
    }
  )

  # Verify structure
  expect_s3_class(result, "data.frame")

  # Verify row names are reset (not duplicated from original dfs)
  if (nrow(result) > 0) {
    expect_true(all(rownames(result) == as.character(seq_len(nrow(result)))))
  }
})

test_that("get_extract_resilient returns NULL when no parent scopes are found", {
  conn <- get_test_auth()

  expect_warning(
    result <- get_extract_resilient(
      urlBase = conn$urlBase,
      auth = conn$auth,
      expName = get_test_big_dataset(),
      childScopeModelId = "NONEXISTENT_SCOPE_MODEL_XYZ",
      showProgress = FALSE,
      maxAttempts = 1
    ),
    regexp = "No parent scopes found|could not be retrieved"
  )
  expect_null(result)
})

# ============================================================================
# Tests for get_report
# ============================================================================

test_that("get_report retrieves data successfully with default parameters", {
  conn <- get_test_auth()

  result <- tryCatch(
    get_report(
      urlBase = conn$urlBase,
      auth = conn$auth,
      repName = get_test_report()
    ),
    error = function(e) {
      skip(paste("Could not retrieve report:", e$message))
    }
  )

  expect_s3_class(result, "data.frame")
  expect_true(ncol(result) > 0)
})

test_that("get_report works with withHistory parameter", {
  conn <- get_test_auth()

  result <- tryCatch(
    get_report(
      urlBase = conn$urlBase,
      auth = conn$auth,
      repName = get_test_report(),
      withHistory = TRUE
    ),
    error = function(e) {
      skip(paste("Could not retrieve report with history:", e$message))
    }
  )

  expect_s3_class(result, "data.frame")
})

test_that("get_report works with custom scopePk", {
  conn <- get_test_auth()

  result <- tryCatch(
    get_report(
      urlBase = conn$urlBase,
      auth = conn$auth,
      repName = get_test_report(),
      scopePk = 1
    ),
    error = function(e) {
      skip(paste("Could not retrieve report for custom scope:", e$message))
    }
  )

  expect_s3_class(result, "data.frame")
})

test_that("get_report returns NULL for an invalid report name", {
  conn <- get_test_auth()

  expect_warning(
    result <- get_report(
      urlBase = conn$urlBase,
      auth = conn$auth,
      repName = "NONEXISTENT_REPORT_XYZ123",
      maxAttempts = 1
    )
  )
  expect_null(result)
})

# ============================================================================
# Tests for get_report_resilient
# ============================================================================

test_that("get_report_resilient retrieves data successfully with default parameters", {
  conn <- get_test_auth()

  result <- tryCatch(
    get_report_resilient(
      urlBase = conn$urlBase,
      auth = conn$auth,
      repName = get_test_big_report(),
      showProgress = FALSE # Disable progress bar for testing
    ),
    error = function(e) {
      skip(paste("Could not retrieve resilient report:", e$message))
    }
  )

  expect_s3_class(result, "data.frame")
  expect_true(nrow(result) >= 0)
  expect_true(ncol(result) > 0)
})

test_that("get_report_resilient works with withHistory parameter", {
  conn <- get_test_auth()

  result <- tryCatch(
    get_report_resilient(
      urlBase = conn$urlBase,
      auth = conn$auth,
      repName = get_test_big_report(),
      withHistory = TRUE,
      showProgress = FALSE
    ),
    error = function(e) {
      skip(paste("Could not retrieve resilient report with history:", e$message))
    }
  )

  expect_s3_class(result, "data.frame")
})

test_that("get_report_resilient works with different childScopeModelId", {
  conn <- get_test_auth()

  # Try with different scope model ID
  result <- tryCatch(
    get_report_resilient(
      urlBase = conn$urlBase,
      auth = conn$auth,
      repName = get_test_big_report(),
      childScopeModelId = "PATIENT",
      showProgress = FALSE
    ),
    error = function(e) {
      skip(paste("Could not retrieve resilient report with custom scope model:", e$message))
    }
  )

  expect_s3_class(result, "data.frame")
})

test_that("get_report_resilient continues on error when continueOnError=TRUE", {
  conn <- get_test_auth()

  # This test verifies that the function continues despite errors
  # We can't easily force an error on specific scopes in integration tests,
  # but we can verify the function completes successfully with continueOnError=TRUE
  result <- tryCatch(
    get_report_resilient(
      urlBase = conn$urlBase,
      auth = conn$auth,
      repName = get_test_big_report(),
      continueOnError = TRUE,
      showProgress = FALSE
    ),
    error = function(e) {
      skip(paste("Could not retrieve resilient report:", e$message))
    }
  )

  expect_s3_class(result, "data.frame")
})

test_that("get_report_resilient returns combined data from multiple scopes", {
  conn <- get_test_auth()

  result <- tryCatch(
    get_report_resilient(
      urlBase = conn$urlBase,
      auth = conn$auth,
      repName = get_test_big_report(),
      showProgress = FALSE
    ),
    error = function(e) {
      skip(paste("Could not retrieve resilient report:", e$message))
    }
  )

  # Verify structure
  expect_s3_class(result, "data.frame")

  # Verify row names are reset (not duplicated from original dfs)
  if (nrow(result) > 0) {
    expect_true(all(rownames(result) == as.character(seq_len(nrow(result)))))
  }
})

test_that("get_report_resilient returns NULL when no parent scopes are found", {
  conn <- get_test_auth()

  expect_warning(
    result <- get_report_resilient(
      urlBase = conn$urlBase,
      auth = conn$auth,
      repName = get_test_big_report(),
      childScopeModelId = "NONEXISTENT_SCOPE_MODEL_XYZ",
      showProgress = FALSE,
      maxAttempts = 1
    ),
    regexp = "Unknown childScopeModelId|Cannot perform resilient download"
  )
  expect_null(result)
})
