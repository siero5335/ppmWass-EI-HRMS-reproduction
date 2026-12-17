# Check the adapted Identity formula against mssearchr 0.2.0 on 250 pairs of
# fixed-seed integer-mass spectra (SI Section S1.2). The reference
# similarities in identity_reference.csv were computed with mssearchr.
source("R/setup.R")
source("R/scoring.R")
set.seed(411)
generate <- function() {
  m <- sort(c(40, sample(41:120, 45), 121))
  p <- sample(2:999, length(m))
  p[1] <- 999
  cbind(m, p)
}
actual <- replicate(250, {
  a <- generate()
  b <- generate()
  1 - identity_distance(a, b, 15)
})
reference <- read.csv("tests/identity_reference.csv")$similarity
stopifnot(length(reference) == 250, max(abs(actual - reference)) < 1e-12)
print(max(abs(actual - reference)))
