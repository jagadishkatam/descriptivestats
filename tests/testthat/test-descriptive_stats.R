testthat::test_that("multiplication works", {
  data.frame(subject=c(1,2,3,4), ARM=c('PLB','HIGH','LOW','LOW'), AGE=c(20,30,40,50))
  result <- descriptive_stats(data.frame(subject=c(1,2,3,4), ARM=c('PLB','HIGH','LOW','LOW'), AGE=c(20,30,40,50)), group=c('ARM'), vars=c('AGE'))
  testthat::expect_equal(nrow(result), 3)
  testthat::expect_equal(ncol(result), 8)
  testthat::expect_message(descriptive_stats(data.frame(subject=c(1,2,3,4), ARM=c('PLB','HIGH','LOW','LOW'), AGE=c(20,30,40,50)), group=c('ARM'), vars=c('AGE')),
                           'successful')
  testthat::expect_equal(result[3,2],
                           dplyr::tibble(n=1))
})

