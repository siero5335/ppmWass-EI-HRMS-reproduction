# Table 1 (ppmWass, cosine and adapted Identity). Run after 03.
# Output: output/table1.csv
x <- read.csv("output/statistics.csv")
primary <- subset(x, (dataset == "RECETOX" & scenario == "noniso") |
                     (dataset == "HREI-MSDB" & scenario == "block"))
methods <- c(ppmWass = "ppmWass", cosine = "Cosine", identity_shared = "Adapted Identity")
format_number <- function(x) sub("-", "−", sprintf("%.2f", 100*x))
rows <- lapply(c("RECETOX", "HREI-MSDB"), function(library) {
  select_metric <- function(name) {
    values <- primary[primary$dataset == library & primary$metric == name,]
    stopifnot(!anyDuplicated(values$method), all(names(methods) %in% values$method))
    values[match(names(methods), values$method),]
  }
  top <- select_metric("Top1")
  rr <- select_metric("MRR")
  difference <- sprintf("%s [%s, %s]", format_number(top$delta),
                        format_number(top$dlo), format_number(top$dhi))
  difference[1] <- "—"
  data.frame(library, method = unname(methods), hits = paste(top$hits, top$N, sep = "/"),
             accuracy = format_number(top$estimate), MRR = sprintf("%.3f", rr$estimate),
             difference)
})
write.csv(do.call(rbind, rows), "output/table1.csv", row.names = FALSE)
