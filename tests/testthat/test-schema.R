test_that("shipped example documents conform to the protsea schema", {
  testthat::skip_if_not_installed("jsonvalidate")
  validate <- jsonvalidate::json_validator(
    system.file("schema", "gsea_result.schema.json", package = "protseaR"),
    engine = "ajv"
  )
  for (name in c("WU2848501_gsea_result.json.gz", "PTM_DPA_gsea_result.json.gz")) {
    path <- system.file("extdata", name, package = "protseaR")
    expect_true(validate(read_gsea_json_text(path), verbose = TRUE), label = name)
  }
})

test_that("the schema rejects a term without its false discovery rate", {
  testthat::skip_if_not_installed("jsonvalidate")
  validate <- jsonvalidate::json_validator(
    system.file("schema", "gsea_result.schema.json", package = "protseaR"),
    engine = "ajv"
  )
  doc <- jsonlite::fromJSON(
    read_gsea_json_text(system.file("extdata", "PTM_DPA_gsea_result.json.gz", package = "protseaR")),
    simplifyVector = FALSE
  )
  to_json <- function(x) jsonlite::toJSON(x, auto_unbox = TRUE, digits = NA, null = "null", na = "null")
  expect_true(validate(to_json(doc), verbose = TRUE))
  category <- doc$data[[1]]$categories[[1]]
  category$terms[[1]]$fdr <- NULL
  doc$data[[1]]$categories[[1]] <- category
  expect_false(validate(to_json(doc)))
})
