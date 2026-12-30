test_that("F11: the index covers every position, including the final window", {
  for (n in c(100:103,126L)) {
    s <- paste0(strrep("a",n-3),"xyz")
    index <- LinkOrgs:::trigram_index(s,"i")
    expect_equal(nrow(index),n-2)
    expect_true("xyz" %in% index$trigram)
  }
  expect_equal(nrow(LinkOrgs:::trigram_index(character(),"i")),0L)
})
