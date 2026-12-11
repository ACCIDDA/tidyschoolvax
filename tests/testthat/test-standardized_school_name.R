test_that("standardized_school_name expands 'elm' only where it means elementary", {
  s <- standardized_school_name
  expect_equal(s("Lincoln Elm"), s("Lincoln Elementary"))
  expect_equal(s("Lincoln Elm School"), s("Lincoln Elementary School"))
  expect_false(grepl("elementary", s("Elm City College Preparatory School")))
  expect_false(grepl("elementary", s("Elm Street School")))
  expect_false(grepl("elementary", s("Elm Grove Academy")))
})
