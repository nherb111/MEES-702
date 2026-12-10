# Natalia Herb
# Function: funtimes::wavk_test()
# Description: Most of this code follows the oyster bootstrap example from
#   class. I started with the original calculation, then write a loop with
#   pre-allocation, then write a faster version that works on a whole matrix.
#   The oyster statistic was one mean per sample, but the WAVK statistic is
#   built from several parts (variation between window averages, variation
#   within windows, and variation in consecutive differences). I asked AI how
#   WAVK differs from the oyster example, which is why wavk_stat_fast()
#   calculates each of these parts separately. I also added checks for NA values, very short time series,
# and invalid inputs.

wavk_stat_loop <- function(boot, Window) {
  B <- ncol(boot)
  results <- numeric(B)
  
  for (i in seq_len(B)) {
    results[i] <- funtimes:::WAVK(boot[, i], Window)$Tns
  }
  
  return(results)
}
  wavk_stat_fast <- function(boot, Window) {
    
    if (!is.matrix(boot) || !is.numeric(boot)) {
      stop("boot is a numeric matrix.")
    }
    if (anyNA(boot)) {
      stop("boot has missing values.")
    }
    if (length(Window) != 1 || !is.numeric(Window) ||
        !is.finite(Window) || Window <= 2 ||
        Window >= nrow(boot) || Window != floor(Window)) {
      stop("set a proper window.")
    }
    
  T <- nrow(boot)
  B <- ncol(boot)
  m <- T - Window + 1
  
  ave_group <- matrix(0, m, B)
  
  for (i in seq_len(m)) {
    ave_group[i, ] <- colMeans(
      boot[i:(i + Window - 1), , drop = FALSE]
    )
  }
  
  # Variation between window averages
  MST <- colSums(
    (ave_group - rep(colMeans(ave_group), each = m))^2
  ) * Window / (T - 1)
  
  # Variation within windows
  MSE <- numeric(B)
  
  for (i in seq_len(m)) {
    win <- boot[i:(i + Window - 1), , drop = FALSE]
    
    MSE <- MSE + colSums(
      (win - rep(ave_group[i, ], each = Window))^2
    )
  }
  
  MSE <- MSE / (T * (Window - 1))
  
  sigma2 <- colSums(diff(boot)^2) / (2 * (T - 1))
  
  results <- sqrt(T / Window) * (MST - MSE) /
    (sqrt(4 / 3) * sigma2)
  
  return(results)
}

## What I asked and what AI told me
#1. How does the WAVK statistic differ from the oyster bootstrap example, and did I need a data frame?**
#The oyster statistic was one mean per resample. The WAVK statistic has several parts: variation between window averages, variation within windows, and variation in consecutive differences.
#AI said I did not need a data frame, because WAVK works directly on numeric vectors and matrices.
#this is why my fast function calculates several components instead of one mean.

#The missing `lavaan` package: a leftover lock folder blocked the install, and AI explained how to delete it and reinstall.
#In the help console, I looked up tryCatch() to familiarize myself with how it works, and then I asked AI to further explain how to apply it. AI explained how to use tryCatch() to catch errors and warnings and display their messages using conditionMessage()