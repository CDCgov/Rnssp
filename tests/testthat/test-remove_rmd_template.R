context("test-remove_rmd_template")

test_that("remove_rmd_template() works!", {
  testthat::skip_if(
    !interactive() &&
      Sys.getenv("RUN_RNSSP_NETWORK_TESTS") != "true",
    paste(
      "Requires live GitHub access; run interactively or set",
      "RUN_RNSSP_NETWORK_TESTS=true."
    )
  )
  add_rmd_template("text_mining", restart = FALSE)
  expect_message(remove_rmd_template("text_mining", restart = FALSE))
  expect_error(remove_rmd_template("text_mining", restart = FALSE))
})
