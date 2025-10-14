
#seq1 <- 10
#seq1.1 <- 5

#seq2 <- 20
#seq2.2 <- 3

#seq3 <- 15
#seq3.3 <- 4

#context("Check simulations")
#source("simulate_reads.r")
#test_that("true seq creation function works", {
  #expect_true(all(colSums(make_true_seqs(seq1, seq1.1)) > 0)) #each column has at least one 1
  #expect_true(all(colSums(make_true_seqs(seq2, seq2.2)) < 3)) #each column has at least one 0
  #expect_true(all(make_true_seqs(seq3, seq3.3) %in% c(0,1))) #all values are either 0 or 1
#})


library(testthat)
source("simulate_reads.r")  
context("Check simulations")

test_that("make_true_seqs respects num_nonzero_per_site", {
  n_snps <- 5
  n_seqs <- 4
  num_ones <- c(2, 1, 3, 4, 0)
  result <- make_true_seqs(n_snps, n_seqs, num_ones)
  expect_equal(colSums(result), num_ones)
  expect_equal(nrow(result), n_seqs)
  expect_equal(ncol(result), n_snps)
  expect_true(all(result %in% c(0,1)))
  
  num_ones <- c(0, n_seqs)
  result <- make_true_seqs(2, n_seqs, num_ones)
  expect_equal(result[,1], rep(0, n_seqs))
  expect_equal(result[,2], rep(1, n_seqs))
})


test_that("make_true_seqs works for all-zero columns", {
  n_snps <- 4
  n_seqs <- 5
  num_ones <- rep(0, n_snps)
  result <- make_true_seqs(n_snps, n_seqs, num_ones)
  expect_true(all(result == 0))
})

