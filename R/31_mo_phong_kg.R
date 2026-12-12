## 31_mo_phong_kg.R -- Monte Carlo cho mô hình không gian - thời gian (56 tỉnh, 12 năm, W thật), tối đa 3 lõi
##   Rscript R/31_mo_phong_kg.R [số lần lặp = 500] [hoán vị = 199]
## Thiết kế: tham số = ước lượng của mẫu; rho_ben in {0; ước lượng}. Báo cáo: trung bình, độ lệch chuẩn của rho_ben, rho_ngan;
## tỷ lệ bác bỏ của kiểm định hoán vị mức 5% (cỡ khi rho_ben = 0, lực khi rho_ben = ước lượng).
txt <- readLines("R/30_khong_gian.R"); i <- grep("^## ---------------- kiểm định hoán vị", txt)
commandArgs <- function(...) c("1", "1"); eval(parse(text = txt[1:(i - 1)]))       # nạp số liệu, W, hàm khớp, hàm mô phỏng
rm(commandArgs); a <- base::commandArgs(TRUE)
R_LAP <- if (length(a) >= 1) as.integer(a[1]) else 500L; NP <- if (length(a) >= 2) as.integer(a[2]) else 199L
mot <- function(k, e) { set.seed(SEED + 5e4 + k); Rs <- sinh(e); Ms <- mo_men(Rs, hw$A)
  f <- tryCatch(khop(Ms, hw), error = function(err) rep(NA_real_, 13))
  t0 <- tk_hv(Ms); hvs <- replicate(NP, tk_hv(mo_men(Rs[sample.int(n), ], hw$A)))
  c(rho_ben = f[[1]], rho_ngan = f[[2]], ty_ben = f[[5]], bac_bo = mean(c(hvs, t0) >= t0) <= 0.05) }
tk_hv <- function(M) mean(M[, "W"] / M[, "I"])
KQ <- rbindlist(lapply(c(0, E0[["rho_ben"]]), function(rp) { e <- E0; e[["rho_ben"]] <- rp; t0 <- Sys.time()
  X <- do.call(rbind, mclapply(seq_len(R_LAP), mot, e = e, mc.cores = LOI))
  cat(sprintf("rho_ben = %.3f: %d lần, %.0f giây\n", rp, R_LAP, as.numeric(difftime(Sys.time(), t0, units = "secs"))))
  data.table(rho_that = rp, tb_rho_ben = mean(X[, 1], na.rm = TRUE), dlc_rho_ben = sd(X[, 1], na.rm = TRUE), tb_rho_ngan = mean(X[, 2], na.rm = TRUE),
             dlc_rho_ngan = sd(X[, 2], na.rm = TRUE), tb_ty_ben = mean(X[, 3], na.rm = TRUE), ty_le_bac_bo = mean(X[, 4], na.rm = TRUE), so_lan = R_LAP) }))
fwrite(KQ, file.path(DIR_KQ, "kg_mo_phong.csv")); print(KQ)
