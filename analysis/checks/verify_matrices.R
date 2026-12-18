# SI Section S2.7: the recomputed combined matrices must equal those of
# secondary/main_clean and come from a clean checkout of ppmWass 0.0.3. The
# stored results record the archived commit c17d44d; a rerun from tag v0.0.3
# records 5ff9bb0. Both commits have the same file tree.
old <- "secondary/main_clean"
new <- "secondary/recomputed"
param <- read.csv(file.path(new,"main_run_parameters_tol15.csv"))
getp <- function(k) param$value[param$parameter==k]
release <- c("c17d44d10ef37f233fde847a2a0ddfad5afabe28",
             "5ff9bb01fe9267e3ca55b66503cb9406f291e86b")
sha <- getp("package_commit")
stopifnot(length(sha)==1, sha %in% release,
          identical(getp("distance_generation_commit"),sha),
          identical(getp("package_tree_dirty"),"FALSE"))
paths <- list.files(old,pattern="^dist_.*_tol15[.]rds$",recursive=TRUE)
stopifnot(length(paths)==14)
checks <- do.call(rbind,lapply(paths,function(f){
  x <- readRDS(file.path(old,f))
  y <- readRDS(file.path(new,f))
  stopifnot(identical(dimnames(x),dimnames(y)),identical(dim(x),dim(y)))
  data.frame(file=f,commit=sha,maximum_difference=max(abs(x-y)),
             identical_values=identical(as.numeric(x),as.numeric(y)))
}))
write.csv(checks,"secondary/matrix_comparison.csv",row.names=FALSE)
print(checks)
stopifnot(all(is.finite(checks$maximum_difference)),all(checks$maximum_difference<=1e-12))
