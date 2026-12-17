# Combine the seven-method and two additional perturbation runs after checking
# that every query, condition and seed is identical. Writes per-condition
# means to secondary/comparison/ (input of figures/figure_s6.R).
root <- "secondary/perturb_extra"
paths <- list.files("secondary","^perturb_[a-z_]+$",full.names=TRUE)
paths <- paths[basename(paths)!="perturb_extra"]
names(paths) <- sub("^perturb_","",basename(paths))
stopifnot(length(paths)==7)
paths <- c(paths, comp05=file.path(root,"comp05"),identity_shared=file.path(root,"identity_shared"))
stopifnot(all(file.exists(file.path(paths,"DONE"))))
out <- "secondary/comparison"
dir.create(out,showWarnings=FALSE)
for(channel in c("score_level","regenerated_representation","reference_anchor_error")){
  read_queries <- function(p) read.csv(file.path(p,channel,"per_query_tie_aware.csv"))
  ref <- read_queries(paths[["composite"]])
  cols <- c("condition_id","condition_seed","query_index","query_id","target_library_id",
            "fragment_seed","derived_seed")
  expected <- if(channel=="reference_anchor_error") 6L else 24L
  stopifnot(nrow(ref)==643*expected,all(table(ref$condition_id)==643))
  scores <- lapply(names(paths),function(m){
    z <- read_queries(paths[[m]])
    stopifnot(identical(z[cols],ref[cols]),all(z$method==m),
              all(is.finite(z$top1_fractional)),all(z$top1_fractional>=0 & z$top1_fractional<=1))
    z$top1_fractional
  })
  names(scores) <- names(paths)
  by_condition <- aggregate(as.data.frame(scores),ref[c("perturbation_kind","magnitude_ppm")],mean)
  write.csv(by_condition,file.path(out,paste0(channel,".csv")),row.names=FALSE)
  print(by_condition)
}
for (m in c("comp05","identity_shared")) {
  for(f in c("regenerated_representation/representation_regeneration_qc.csv",
             "score_level/direct_perturbation_qc.csv")) {
    a <- read.csv(file.path(paths[["composite"]],f))
    b <- read.csv(file.path(paths[[m]],f))
    keys <- setdiff(names(a),"method")
    stopifnot(identical(a[keys],b[keys]))
  }
}
file.create(file.path(out,"DONE"))
