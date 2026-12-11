# Tests for summary.art
# 
# Author: mjskay
###############################################################################

library(testthat)
library(ARTool)

context("summary.art")

test_that("summary(art) gives a warning on models with approx nonzero F on aligned responses not of interest", {
    df = data.frame(y=1:20, a=factor(rep(c(1,2),10)))
    df$c = df$a
    df$c[[2]] = "1"
    df$c[[3]] = "2"
    m = art(y ~ a*c, data=df)
    
    expect_warning(summary(m), "F values of ANOVAs on aligned responses not of interest are not all ~0. ART may not be appropriate.")
})

test_that("summary.art checks large-sample residuals per observation", {
    set.seed(42)
    n = 100000
    df = data.frame(
        age = factor(rep(seq_len(8), each = n / 8)),
        sex = factor(rep(1:2, length.out = n)),
        income = rlnorm(n, meanlog = 10.5, sdlog = 1.2)
    )
    m = art(income ~ age * sex, data = df)

    result = summary(m)
    expect_s3_class(result, "summary.art")
    expect_identical(result$aligned.col.sums, colSums(m$aligned))

    m$aligned[[1]] = m$aligned[[1]] + 0.01
    expect_error(summary(m), "Aligned responses do not sum")
})
