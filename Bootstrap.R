#Exercise 2
set.seed(100)
oysters <- rnorm(100, mean = 78, sd = 14)
# Treat oysters as the observed sample from this point onward.

#1 
#sample size
n <- length(oysters)

#sample indices with replacement 
indices <- sample.int(n, size = n, replace = TRUE)
head(indices)
sort(indices)
resampled_oysters <- oysters[indices] #could use sample but could treat it as a limit from one to another value.
mean(resampled_oysters) #get the mean multiple times to get a distribution of all the means

#2
boot_mean_loop <- function(x, n_boot = 1000) {
  n <- length(x)
  boot_means <- numeric(n_boot)
  for (i in seq_len(n_boot)) {
    indices <- sample.int(n, size = n, replace = TRUE)
    boot_means[i] <- mean(x[indices])
  }
  return(boot_means)
}

#3
set.seed(702)
boot_means = boot_mean_loop(oysters)
hist(boot_means)

set.seed(702)
boot_means2 = boot_mean_loop(oysters)
identical(boot_means, boot_means2) #because set seed its identical

#4
quantile(boot_means, c(0.025, 0.975)) #95% bootstrap interval for the mean, not guaranteed to be symmeytic but there are other ways. 
mean(oysters)