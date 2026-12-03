context("test-add_rmd_template")

test_that("add_rmd_template() works!", {
  testthat::skip_if(
    !interactive() &&
      Sys.getenv("RUN_RNSSP_NETWORK_TESTS") != "true",
    paste(
      "Requires live GitHub access; run interactively or set",
      "RUN_RNSSP_NETWORK_TESTS=true."
    )
  )
  expect_error(add_rmd_template(""))
  expect_error(add_rmd_template("NEWS.md"))
  expect_message(add_rmd_template("state_ed_report", restart = FALSE))
})
