rm(list = ls())

# One simulated sample, using known population parameters
one_mean <- function(n = 30) {
  mean(rnorm(n, mean = 78, sd = 14))
}
# 1 MC means----
#MC = 1000
set.seed(702)
means <- replicate(1000, one_mean())
head(means)
length(means)

head(replicate(1000, one_mean())) #different numbers

set.seed(702)
head(replicate(1000, one_mean())) #same numbers again

mean(means)

sd(means)#se= sd(x)/sqrt n, =se

14 / sqrt(30)

sd(means) / sqrt(length(means))

bad_means <- replicate(10, {
  set.seed(702)
  one_mean() #all the same, setting seed within each meaning no variability, set seed outside the loop.
  

})

# MC t-test----
one_ttest <- function(x) {
  x = rnorm(n=15)
  t.test(x)$p.value #extract p-value
}

set.seed(702)
t_res <- replicate(1000, {
  one_ttest()
})

#Empirical level of the test
mean(t_res <0.05)


