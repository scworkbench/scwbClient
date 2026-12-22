library(scwbClient)
path <- tempfile()
scworkbench::wb_close_bundle(scworkbench::wb_init_bundle(path))
wb <- scwb_open(path, read_only = TRUE)
hits <- wb$search("de")
original <- as.data.frame(hits)
lines <- capture.output(ret <- print(hits))
stopifnot(is.data.frame(hits), identical(ret, hits),
          identical(as.data.frame(hits), original),
          identical(capture.output(print(hits, full = TRUE)), capture.output(print(original))),
          identical(hits$operation, original$operation),
          length(lines) == 1L + min(8L, nrow(hits)),
          grepl(paste("of", nrow(hits), "matching"), lines[1], fixed = TRUE))
if (nrow(hits) > 8L) {
  stopifnot(identical(hits[9, "operation"], original$operation[9]),
            !any(grepl(paste0(hits$operation[9], " ["), lines, fixed = TRUE)))
  for (i in seq_len(8L)) stopifnot(grepl(hits$operation[i], lines[i + 1L], fixed = TRUE))
}
if ("scwbstatistics::de_wilcox" %in% hits$operation)
  stopifnot(any(grepl("scwbstatistics::de_wilcox", lines, fixed = TRUE)))
empty <- wb$search("impossible_search_zzzzzzzzzz")
stopifnot(!nrow(empty), grepl("0 of 0", capture.output(print(empty))[1]))
diagnostic <- wb$search(test = "wilcoxon", explain = TRUE)
if (nrow(diagnostic)) stopifnot(any(grepl("conflicts", capture.output(print(diagnostic)))))
wb$close()
