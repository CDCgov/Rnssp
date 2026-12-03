context("test-list_templates")

test_that("list_templates() works!", {
  testthat::skip_if(
    !interactive() &&
      Sys.getenv("RUN_RNSSP_NETWORK_TESTS") != "true",
    paste(
      "Requires live GitHub access; run interactively or set",
      "RUN_RNSSP_NETWORK_TESTS=true."
    )
  )
  list_templates()
  expect_type(list_templates(), "character")
  expect_vector(list_templates())
  expect_type(list_templates(as.table = TRUE), "list")
  expect_s3_class(list_templates(as.table = TRUE), "data.frame")
  expect_s3_class(list_templates(as.table = TRUE), "tbl_df")
  expect_s3_class(list_templates(as.table = TRUE), "tbl")
})
