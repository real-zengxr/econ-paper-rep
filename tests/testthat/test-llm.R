test_that("OpenAI payload requests strict structured output without storage", {
  payload <- openai_payload("evidence", "test-model")
  expect_false(payload$store)
  expect_equal(payload$text$format$type, "json_schema")
  expect_true(payload$text$format$strict)
  expect_equal(payload$model, "test-model")
  expect_true(all(c("wrangling_code", "model_code", "exhibit_mappings") %in% payload$text$format$schema$required))
})
