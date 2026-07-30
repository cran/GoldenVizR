test_that("rule registry has 25 ordered rules", {
  rules <- goldenviz_rules()
  expect_s3_class(rules, "data.frame")
  expect_equal(nrow(rules), 25)
  expect_equal(rules$id, paste0("R", 1:25))
  expect_equal(unique(rules$family), c("Completeness", "Readability", "Integrity"))
})
