# Figure 1 data: shift only the base peak of a copy of the RECETOX
# cis-phenothrin spectrum and recompute cosine and transport distances.
# Outputs: output/reference.csv, output/sweep.csv.
source("R/setup.R")
source("R/scoring.R")
X <- load_spectra()
f <- X[[1]]$spectra$frag_list
a <- f[[grep("^cis-Phenothrin __REC_", names(f))]]
j <- which.max(a[,2])
write.csv(data.frame(mz = a[,1], intensity = a[,2]), "output/reference.csv", row.names = FALSE)
# Sample on both sides of the cutoffs to avoid floating-point ambiguity.
shifts <- sort(c(setdiff(seq(0, 55, .5), c(15, 45)), 14.9, 15.1, 44.9, 45.1,
                 14.999, 15.001, 44.998, 45.002))
sweep <- do.call(rbind, lapply(shifts, function(s) {
  b <- a
  b[j,1] <- a[j,1]*(1 + s/2e6)/(1 - s/2e6)   # symmetric ppm shift of s
  data.frame(shift = s, mass = b[j,1], cos15 = 1 - pkg$cosine_distance(a, b, 15),
    cos45 = 1 - pkg$cosine_distance(a, b, 45), binary45 = binary_distance(a, b),
    linear45 = pkg$ppm_wasserstein_distance(a, b, 15))
}))
# For one moved peak the distance equals intensity x capped cost (SI S1.2).
stopifnot(max(abs(sweep$linear45 - a[j,2]*pmin(shifts/45, 1))) < 1e-8)
write.csv(sweep, "output/sweep.csv", row.names = FALSE)
