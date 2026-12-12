## 42_vung.R -- phân rã khoảng cách năng suất thành phần giữa sáu vùng và phần trong vùng, theo mô hình thành phần
## có hệ số tải theo giai đoạn (cùng hàm với R/40_chinh.R). Bootstrap phân tầng theo vùng (lấy lại tỉnh trong từng vùng).
##   Rscript R/42_vung.R [B = 499]
txt <- readLines("R/40_chinh.R"); i <- grep("^## ---------------- bootstrap theo tỉnh", txt)
B0 <- commandArgs(TRUE); commandArgs <- function(...) c("1", "1"); eval(parse(text = txt[1:(i - 1)])); rm(commandArgs)
B <- if (length(B0)) as.integer(B0[1]) else 499L
P0 <- fread(file.path(DIR_KQ, "pb_thuoc_do.csv"), colClasses = list(character = "tinh"))
vg <- fread(file.path(DIR_KQ, "pb_tinh.csv"), colClasses = list(character = "tinh"))[, .(tinh, vung)]
P0 <- merge(P0, vg, by = "tinh")
tach <- function(P) { P <- copy(P)[, giua := mean(r), by = .(vung, nam)][, trong_vung := r - giua]; P }
f <- function(P) { P <- tach(P); out <- c()
  for (cot in c("r", "giua", "trong_vung")) { R <- ma_tran(P, cot); yrs <- as.integer(colnames(R)); e <- khop(C_mau(R), yrs)
    v1b <- e[["sp"]]; v2b <- e[["lp"]]^2 * e[["sp"]]; v1n <- e[["sa"]] + e[["se"]]; v2n <- e[["la"]]^2 * e[["sa"]] + e[["le"]]^2 * e[["se"]]
    out <- c(out, setNames(c(v1b, v2b, v1n, v2n), paste0(cot, c("_ben_1", "_ben_2", "_ngan_1", "_ngan_2")))) }
  out }
e <- f(P0)
tt <- unique(P0[, .(tinh, vung)])
bs <- do.call(rbind, mclapply(seq_len(B), function(b) { set.seed(SEED + 9e4 + b)
  k <- unlist(lapply(split(tt$tinh, tt$vung), function(s) s[sample.int(length(s), replace = TRUE)]))
  Pb <- rbindlist(lapply(seq_along(k), function(j) P0[tinh == k[j]][, tinh := paste0(tinh, "_", j)]))
  tryCatch(f(Pb), error = function(err) rep(NA, length(e))) }, mc.cores = LOI))
colnames(bs) <- names(e)
KV <- data.table(chi_so = names(e), uoc = e, lo = apply(bs, 2, quantile, .025, na.rm = TRUE), hi = apply(bs, 2, quantile, .975, na.rm = TRUE))
fwrite(KV, file.path(DIR_KQ, "pb_vung.csv")); print(KV[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 4) else v)])
## ---- theo phản biện RDE: tỷ phần giữa vùng, chênh lệch hai giai đoạn, và mốc so sánh khi gán vùng ngẫu nhiên (hoán vị nhãn vùng, giữ cỡ vùng) ----
ty <- function(v) c(ty1 = v[["giua_ben_1"]] / (v[["giua_ben_1"]] + v[["trong_vung_ben_1"]]), ty2 = v[["giua_ben_2"]] / (v[["giua_ben_2"]] + v[["trong_vung_ben_2"]]))
t0 <- ty(e); t0 <- c(t0, chenh = t0[["ty2"]] - t0[["ty1"]])
tb <- t(apply(bs, 1, function(v) { x <- ty(v); c(x, chenh = x[["ty2"]] - x[["ty1"]]) }))
BP <- if (length(B0) >= 2) as.integer(B0[2]) else 999L
hv <- do.call(rbind, mclapply(seq_len(BP), function(b) { set.seed(SEED + 9.5e4 + b); vv <- setNames(sample(tt$vung), tt$tinh)
  Pp <- copy(P0)[, vung := vv[tinh]]; tryCatch({ x <- ty(f(Pp)); c(x, chenh = x[["ty2"]] - x[["ty1"]]) }, error = function(err) rep(NA, 3)) }, mc.cores = LOI))
TV <- data.table(chi_so = names(t0), uoc = t0, lo = apply(tb, 2, quantile, .025, na.rm = TRUE), hi = apply(tb, 2, quantile, .975, na.rm = TRUE),
                 tb_ngau_nhien = colMeans(hv, na.rm = TRUE), p95_ngau_nhien = apply(hv, 2, quantile, .95, na.rm = TRUE),
                 p_hoan_vi = sapply(seq_along(t0), function(k) mean(c(hv[, k], t0[k]) >= t0[k], na.rm = TRUE)), so_tinh = nrow(tt), so_vung = uniqueN(tt$vung))
fwrite(TV, file.path(DIR_KQ, "rde_vung.csv")); print(TV[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 3) else v)])
