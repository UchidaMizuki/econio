test_that("econio loads dibble, whose methods saved tables need", {
  expect_contains(names(getNamespaceImports("econio")), "dibble")
})
