# Relevance is defined by the first 14 characters of the registered InChIKey
# (the connectivity block).
connectivity <- function(inchikey) substr(inchikey, 1, 14)

# A query needs another record with the same connectivity and the same
# isotope-labeling status. Records whose only partner differs in labeling
# (perylene-d12 and phenanthrene-d10) are kept as candidates but not queried.
primary_queries <- function(records) {
  block <- connectivity(records$inchikey)
  labeled <- grepl("[2H]", records$smiles, fixed = TRUE)
  which(multi(paste(block, labeled)))
}

# The two RECETOX connectivity groups with uncertain sugar-derivative
# annotations (mannose/allose and glucose/galactose; SI Section S1.3).
sugars <- function(block) which(block %in% c("LLVFXXKDPAPSCJ", "PPFHNIVPOLWPCF"))
