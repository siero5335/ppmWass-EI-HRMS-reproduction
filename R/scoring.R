# Pairwise scores for the fragment-only comparison. Smaller values indicate
# closer matches (dissimilarities, 1 - similarity for similarity scores).

# Symmetric relative separation (ppm) between all peaks of a and b.
ppm <- function(a, b) outer(a[,1], b[,1], "-") / outer(a[,1], b[,1], "+") * 2e6

# Adapted Identity (Samokhin, 2024) on ppm-aligned bins. The ratio term uses
# pairs of shared bins that are adjacent in the aligned union. The number of
# shared peaks follows mssearchr 0.2.0.
identity_distance <- function(a, b, tolerance) {
  bins <- pkg$align_spectra(a, b, tolerance)
  p <- bins$p
  q <- bins$q
  mass <- bins$mz
  shared <- which(p > 0 & q > 0)
  n <- length(shared)
  cosine2 <- sum(mass * sqrt(p*q))^2 / (sum(mass*p) * sum(mass*q))
  right <- shared[-1L][diff(shared) == 1L]
  if (!length(right)) return(1 - cosine2)
  log_ratio <- log(p[shared] / q[shared])
  ratios <- exp(-abs(diff(log_ratio)[diff(shared) == 1L])/2)
  ratio <- weighted.mean(ratios, mass[right])
  1 - (n*cosine2 + length(right)*ratio)/(n + length(right))
}

# Binary transport control: zero cost up to the limit, one beyond it.
# Only the cost matrix differs from ppmWass; transport solves the LP exactly.
binary_distance <- function(a, b, limit = 45) {
  cost <- 1 * (abs(ppm(a,b)) > limit)
  plan <- transport::transport(a[,2]/sum(a[,2]), b[,2]/sum(b[,2]), costm = cost)
  sum(plan$mass * cost[cbind(plan$from,plan$to)])
}

# All scores for query i and candidate j at matching tolerance tol (ppm).
# The ppmWass cost saturates at 3 x tol. The additional methods are computed
# only at the 15 ppm reference setting.
score_pair <- function(fragments, i, j, tol) {
  a <- fragments[[i]]
  b <- fragments[[j]]
  # Exact OT is called with the lower index first, as in the original
  # distance matrices, so that tied optimal plans give identical values.
  x <- fragments[[min(i,j)]]
  y <- fragments[[max(i,j)]]
  core <- c(ppmWass = pkg$ppm_wasserstein_distance(x,y,ppm = tol,ot_method = "exact"),
            cosine = pkg$cosine_distance(a,b,tol),
            identity_shared = identity_distance(a,b,tol))
  if (tol != 15) return(core)
  c(core, hard45 = binary_distance(a,b),
    hellinger = pkg$hellinger_distance(a,b,tol),
    weighted_cosine = pkg$weighted_cosine_distance(a,b,tol),
    composite = pkg$composite_distance(a,b,tol),
    comp05 = pkg$composite_distance(a,b,tol,mass_power = 0.5),
    weighted_entropy = pkg$entropy_distance(a,b,tol),
    entropy_unweighted = pkg$entropy_unweighted_distance(a,b,tol))
}
