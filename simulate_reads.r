#HW 6
#setwd("/Users/k.tuzz/Desktop/Stats/Stat Computing")

#' @param n_snps The length of the sequence
#' @param n_true_seqs The number of sequences
#' @return A matrix of 0's and 1's with number of rows equal to n_snps and number of columns equal to n_true_seqs
#' @return Matrix of 0s and 1s, n_true_seqs rows by n_snps columns
make_true_seqs <- function(n_snps, n_true_seqs, num_nonzero_per_site) {
  if(length(num_nonzero_per_site) != n_snps) {
    stop("num_nonzero_per_site must have length equal to n_snps")
  }
  if(any(num_nonzero_per_site < 0 | num_nonzero_per_site > n_true_seqs)) {
    stop("Each element of num_nonzero_per_site must be between 0 and n_true_seqs")
  }
  true_seqs <- matrix(0, nrow = n_true_seqs, ncol = n_snps)
  for(i in 1:n_snps) {
    if(num_nonzero_per_site[i] > 0) {
      ones_indices <- sample(n_true_seqs, num_nonzero_per_site[i])
      true_seqs[ones_indices, i] <- 1
    }
  }
  
  return(true_seqs)
}
