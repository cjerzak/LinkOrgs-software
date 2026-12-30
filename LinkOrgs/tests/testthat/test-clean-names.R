test_that("F10: punctuation removal does not leave repeated spaces", {
  x <- data.frame(a=c("Johnson & Johnson","Bank ,  \t of England"))
  y <- data.frame(b=c("johnson johnson","bank of england"))
  z <- LinkOrgs(x,y,by.x="a",by.y="b",algorithm="fuzzy",MaxDist=0,
                ReturnProgress=FALSE,nCores=1)
  expect_equal(z$a,x$a)
  expect_equal(z$b,y$b)
  expect_equal(z$stringdist,c(0,0))
})

test_that("F10: default normalization is idempotent and optional steps remain independent", {
  keys <- c("A  & B","三菱　　商事","",NA_character_,"  \t...!   ")
  clean <- function(x) LinkOrgs:::preprocess_aliases(x,TRUE,TRUE,TRUE)
  expect_identical(clean(clean(keys)),clean(keys))
  expect_false(any(grepl("  ",clean(keys))))
  expect_identical(LinkOrgs:::preprocess_aliases(keys,FALSE,FALSE,FALSE),keys)
  expect_identical(LinkOrgs:::preprocess_aliases("A & B",FALSE,TRUE,FALSE),"A  B")
})
