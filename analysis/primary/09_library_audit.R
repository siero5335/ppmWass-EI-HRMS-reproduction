# Library audit for SI Section S1.3: query and group counts, source
# collections, label categories of eligible groups, the duplicated HREI-MSDB
# peak list and nitrogen-containing fragments in the RECETOX sugar records.
# Outputs: output/records.csv, targets.csv, sugar_peaks.csv,
#          sugar_summary.csv, all_160.csv.
source("R/setup.R")
source("R/labels.R")
X <- load_spectra()
inputs <- required_path("PW_INPUTS")
write_output <- function(x, name) write.csv(x, paste0("output/", name, ".csv"), row.names = FALSE, na = "")

## Query and group counts; source collection of each RECETOX record.
for (dataset in names(X)) {
  s <- X[[dataset]]$spectra
  records <- s$df_spec
  block <- connectivity(records$inchikey)
  i <- primary_queries(records)
  print(data.frame(dataset, library = nrow(records), queries = length(i),
                   groups = length(unique(block[i]))))
  stopifnot(!anyDuplicated(records$id))
  if (dataset == "RECETOX") {
    stopifnot(nrow(records) == 643, length(i) == 117, !anyDuplicated(lapply(s$frag_list, unname)))
    # Rows 1-265 of the merged file are the Metabolome library.
    source_row <- as.integer(sub(".* __REC_", "", records$id))
    collection <- ifelse(source_row <= 265, "Metabolome", "Exposome")
    write.csv(data.frame(source_row, collection, id = records$id, inchikey = records$inchikey,
                         query = seq_along(block) %in% i), "output/records.csv", row.names = FALSE)
    print(table(collection))
    print(tapply(block, collection, function(x) sum(table(x) > 1)))
  } else stopifnot(nrow(records) == 329, length(i) == 84)
}

## Label categories of the 51 eligible RECETOX connectivity groups.
records <- X$RECETOX$spectra$df_spec
records$id <- sub(" __REC_[0-9]+$", "", records$id)
stem <- trimws(sub("[ _]+(isomer|spectra) *[0-9]+$", "", records$id, ignore.case = TRUE))
eligible <- primary_queries(records)
blocks <- connectivity(records$inchikey)
groups <- split(eligible, blocks[eligible])
category <- vapply(groups, function(rows) {
  if (length(unique(stem[rows])) > 1) return("distinct")
  if (length(unique(records$id[rows])) == 1) return("same_name")
  if (all(grepl("spectra", records$id[rows]))) return("spectra")
  "isomer"
}, "")
print(table(category))

## HREI-MSDB records 239 and 240 share an identical peak list.
records <- X[["HREI-MSDB"]]$spectra$df_spec
lines <- readLines(file.path(inputs, "HREI-MSDB.msp"), warn = FALSE)
samples <- sub('.*Sample=([^"]+).*', '\\1', grep("^Comments:", lines, value = TRUE))
stopifnot(length(samples) == nrow(records), records$ei[239] == records$ei[240])

## Raw peaks of the Metabolome records (the part of the merged file before
## the Exposome library), used for the sugar annotation check.
p <- file.path(inputs, "RECETOX_merged.msp")
b <- readBin(p, "raw", file.size(p))
j <- grepRaw("NAME: Perylene_2H12", b, fixed = TRUE)
stopifnot(length(j) == 1)
b <- b[seq_len(j - 1)]
tmp <- tempfile()
writeBin(b, tmp)
stopifnot(tools::md5sum(tmp) == "1ec2a7ed771f29bf89c4bf5e63d870ab")
l <- readLines(tmp, warn = FALSE)
unlink(tmp)
starts <- grep("^NAME: ", l)
stopifnot(length(starts) == 265)
spec <- lapply(seq_along(starts), function(i) {
  y <- l[starts[i]:(c(starts[-1], length(l) + 1)[i] - 1)]
  field <- function(k) substring(y[startsWith(y, paste0(k, ": "))], nchar(k) + 3)
  r <- y[grepl("^[0-9]+[.]", y)]
  stopifnot(length(r) == as.numeric(field("Num Peaks")))
  h <- strsplit(r, "\t")
  inten <- as.numeric(sapply(h, "[", 2))
  data.frame(row = i, name = field("NAME"), formula = field("FORMULA"),
    block = substr(field("INCHIKEY"), 1, 14), ri = as.numeric(field("RETENTIONINDEX")),
    prec = as.numeric(field("PRECURSORMZ")), mz = as.numeric(sapply(h, "[", 1)),
    bp = 100 * inten/max(inten), ann = sapply(h, "[", 3))
})
x <- do.call(rbind, spec)
stopifnot(all(is.finite(x$mz)))

## Theoretical masses of positive ions: the five N-containing fragments
## annotated in Glucose isomer 1 and two reference fragments without N.
atoms <- c(C = 12, H = 1.00782503223, N = 14.00307400443, O = 15.99491461957, Si = 27.97692653465)
ion <- function(e) as.vector(as.matrix(e) %*% atoms) - 0.000548579909
E <- rbind(c(4, 10, 1, 0, 1), c(5, 12, 1, 1, 1), c(6, 14, 1, 2, 1), c(11, 24, 1, 3, 2),
           c(14, 34, 1, 4, 3), c(8, 20, 0, 2, 2), c(13, 31, 0, 3, 3))
colnames(E) <- names(atoms)
mass <- ion(E)
tag <- paste0("m", floor(mass))
write_output(data.frame(tag, E, mass), "targets")

# Peaks within 10 ppm of each theoretical mass.
M <- do.call(rbind, lapply(seq_along(mass), function(i) {
  a <- mass[i]
  v <- x[abs(x$mz - a) <= 1e-05 * a, ]
  data.frame(v, tag = tag[i], theory = a, ppm = (v$mz/a - 1) * 1e+06)
}))
stopifnot(!anyDuplicated(M[c("row", "tag")]))
sel <- grepl(paste0("^(Mannose|Allose|Galactose|Glucose|Fructose|Xylose|Ribose|Maltose|",
                    "Maltotriose|Sucrose|Myo-inositol|Galactitol|Ribitol|Sorbitol|Mannitol|",
                    "Arabitol|2-Deoxyglucose)_"), x$name)
S <- unique(x[sel, 1:6])
D <- M[M$row %in% S$row, ]
fragments <- X$RECETOX$spectra$frag_list
D$retained <- mapply(function(id, target) {
  if (!id %in% names(fragments)) return(NA)
  any(abs(fragments[[id]][,1]/target - 1) < 1e-5)
}, paste0(D$name, " __REC_", D$row), D$theory)
write_output(D, "sugar_peaks")
for (k in tag) {
  y <- D[D$tag == k, ]
  S[[k]] <- round(y$bp[match(S$row, y$row)], 2)
}
write_output(S, "sugar_summary")
print(S[, c(1, 2, 7:13)], row.names = FALSE, width = 150)
write_output(subset(M, tag == "m160"), "all_160")
