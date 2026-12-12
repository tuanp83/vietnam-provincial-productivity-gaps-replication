## 50_phan_bien_RDE.R -- các phép kiểm tra bổ sung theo phản biện RDE (12/12/2026)
##   Rscript R/50_phan_bien_RDE.R [B = 499] [BI = 199]
## (1) sigma-hội tụ của thành phần bền: kiểm định lambda_p = 1 (bootstrap tham số cho thống kê D)
## (2) hệ số hội tụ OLS ngụ ý theo phi_p (1; ước lượng; 0,98 ~ hội tụ 2%/năm; 0,95)
## (3) độ bền: mức chặn s_j, năm đổi chế độ, trọng số đường chéo, bảng không cân bằng, bỏ DN FDI lớn nhất
## (4) mẫu: ô và tỉnh bị loại
## (5) cách đọc năng suất doanh thu: tỷ suất lợi nhuận, tiền lương, VA phi lao động trên vốn, tăng đầu vào
## (6) đặc điểm ban đầu: R2 hiệu chỉnh, R2 ngoài mẫu (bỏ từng tỉnh), dự báo tuyến tính tốt nhất (BLUP) của phần bền
txt <- readLines("R/40_chinh.R"); i <- grep("^KQ <- rbind", txt)
a0 <- commandArgs(TRUE); commandArgs <- function(...) c("1", "1"); eval(parse(text = txt[1:(i - 1)])); rm(commandArgs)
B <- if (length(a0) >= 1) as.integer(a0[1]) else 499L; BI <- if (length(a0) >= 2) as.integer(a0[2]) else 199L
j1 <- grep("^## ---------------- nghịch đảo kiểm định", txt); j2 <- grep("^LUOI <- ", txt)
P0 <- fread(file.path(DIR_KQ, "pb_thuoc_do.csv"), colClasses = list(character = "tinh"))
eval(parse(text = txt[(j1 + 1):(j2 - 1)]))                                  # R0, C0, e0, n0, sinh()
options(width = 220); r3 <- function(z) z[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 3) else v)]

## ---------------- (1) kiểm định lambda_p = 1 ----------------
e_l <- khop(C0, yrs0, fix = c(`6` = 0)); D0 <- e_l[["Q"]] - e0[["Q"]]
Db <- unlist(mclapply(seq_len(BI), function(b) { set.seed(SEED + 5e5 + b); Cs <- C_mau(sinh(e_l, e_l[["phi_ben"]]))
  tryCatch(khop(Cs, yrs0, fix = c(`6` = 0))[["Q"]] - khop(Cs, yrs0)[["Q"]], error = function(err) NA) }, mc.cores = LOI))
LT <- data.table(chi_so = c("lambda2_uoc", "D", "p_lambda1"), uoc = c(e0[["ty_vben"]], D0, mean(c(Db, D0) >= D0, na.rm = TRUE)))

## ---------------- (2) hệ số OLS ngụ ý theo phi_p ----------------
b_ngu_y <- function(e) { Hm <- abs(outer(yrs0, yrs0, "-")); lpv <- ifelse(yrs0 >= NAM_CHIA, e[["lp"]], 1); lav <- ifelse(yrs0 >= NAM_CHIA, e[["la"]], 1); lev <- ifelse(yrs0 >= NAM_CHIA, e[["le"]], 1)
  Cm <- outer(lpv, lpv) * e[["sp"]] * e[["phi_ben"]]^Hm + outer(lav, lav) * e[["sa"]] * e[["phi_ngan"]]^Hm + diag(lev^2 * e[["se"]]); i0 <- which(yrs0 <= 2016); i1 <- which(yrs0 >= 2023)
  v0 <- mean(Cm[i0, i0]); (mean(Cm[i1, i0]) - v0) / v0 }
NY <- rbindlist(lapply(list(c("uoc", NA), c("1", 1), c("0.98", 0.98), c("0.95", 0.95)), function(z) {
  e <- if (is.na(z[2])) e0 else khop(C0, yrs0, phi_p = as.numeric(z[2]))
  data.table(phi_p = z[1], phi_uoc = e[["phi_ben"]], b_ngu_y = b_ngu_y(e), Q = e[["Q"]]) }))
BT <- fread(file.path(DIR_KQ, "pb_beta.csv"))
fwrite(rbind(LT, data.table(chi_so = paste0("b_ngu_y_", NY$phi_p), uoc = NY$b_ngu_y),
             data.table(chi_so = c("b_ols", "b_ols_lo", "b_ols_hi"), uoc = c(BT[chi_so == "beta_ols", uoc], BT[chi_so == "beta_ols", lo], BT[chi_so == "beta_ols", hi])), fill = TRUE),
       file.path(DIR_KQ, "rde_hoi_tu.csv"))
print(LT); print(NY)

## ---------------- (3) độ bền ----------------
w_cheo <- function(R) { R <- sweep(R, 2, colMeans(R)); Tn <- ncol(R); Wt <- matrix(1, Tn, Tn)
  for (t in 1:Tn) for (s in 1:Tn) Wt[t, s] <- nrow(R) / var(R[, t] * R[, s]); Wt / mean(Wt) }
chay2 <- function(ten, tn = TN, chan = c(0.15, 0.85), can_bang = TRUE, nam_chia = 2020L, cheo = FALSE, phi = NULL, fx = NULL, tu_do = FALSE, Bx = B) {
  NAM_CHIA <<- nam_chia
  f <- function(tnx) { m <- do_tfp(tnx, chan = chan, can_bang = can_bang); R <- ma_tran(m$p); yrs <- as.integer(colnames(R))
    e <- khop(C_mau(R), yrs, phi_p = phi, fix = fx, la_tu_do = tu_do, Wt = if (cheo) w_cheo(R) else NULL); c(e, n_tinh = nrow(R), ty_k3 = ty_k(e, 3)) }
  e <- f(tn); tt <- unique(do_tfp(tn, chan = chan, can_bang = can_bang)$p$tinh)
  bs <- do.call(rbind, mclapply(seq_len(Bx), function(b) { set.seed(SEED + b); tryCatch(f(lay_lai(tn, sample(tt, replace = TRUE))), error = function(err) rep(NA, length(e))) }, mc.cores = LOI))
  colnames(bs) <- names(e); NAM_CHIA <<- 2020L; cat(sprintf("%-45s xong\n", ten))
  data.table(dac_ta = ten, chi_so = names(e), uoc = e, lo = apply(bs, 2, quantile, .025, na.rm = TRUE), hi = apply(bs, 2, quantile, .975, na.rm = TRUE))
}
TNb <- fread(file.path(DIR_DL, "tinh_nganh_nam_bo_fdi_lon.csv"), colClasses = list(character = c("tinh", "vsic2")))[nam %in% NAMS]
DB <- rbind(chay2("Cơ sở"), chay2("Chặn s_j ở 0,75", chan = c(0.15, 0.75)), chay2("Chặn s_j ở 0,80", chan = c(0.15, 0.80)),
            chay2("Chặn s_j ở 0,90", chan = c(0.15, 0.90)), chay2("Không chặn s_j", chan = c(0, 1)),
            chay2("Đổi chế độ từ 2019", nam_chia = 2019L), chay2("Đổi chế độ từ 2021", nam_chia = 2021L),
            chay2("Trọng số đường chéo", cheo = TRUE), chay2("Bảng không cân bằng (thêm 3 tỉnh)", can_bang = FALSE),
            chay2("Bỏ 1% DN FDI lớn nhất", tn = TNb), chay2("Áp đặt phi_p = 1", phi = 1), chay2("lambda_a tự do", tu_do = TRUE),
            chay2("56 tỉnh của thước đo OLS", tn = TN[tinh %in% unique(do_ols(d0)$p$tinh)]))
fwrite(DB, file.path(DIR_KQ, "rde_do_ben.csv"))
print(r3(dcast(DB[chi_so %in% c("ty_ben_1", "ty_ben_2", "phi_ben", "ty_vben", "ty_vngan", "ban_ra_ngan", "n_tinh", "ty_k3")], dac_ta ~ chi_so, value.var = "uoc")))

## ---------------- (4) mẫu ----------------
TNa <- fread(file.path(DIR_DL, "tinh_nganh_nam.csv"), colClasses = list(character = c("tinh", "vsic2")))[nam %in% NAMS]
ok <- TNa[, VAd > 0 & K > 0 & L > 0 & L_coK > 0 & COMP > 0]
ngoai <- TNa[!tinh %in% unique(P0$tinh) & !tinh %in% c("97", "98", "99"), .(VA = sum(VA)), by = tinh][, ty_VA := VA / TNa[, sum(VA)]]
MAU <- data.table(chi_so = c("so_o", "so_o_loai", "ty_VA_loai", "ty_L_loai", "o_VA_am", "o_K_thieu", "o_COMP_khong", "so_tinh_ngoai", "ty_VA_tinh_ngoai"),
                  uoc = c(nrow(TNa), sum(!ok), TNa[!ok, sum(pmax(VA, 0))] / TNa[, sum(VA)], TNa[!ok, sum(L)] / TNa[, sum(L)],
                          TNa[, sum(!(VAd > 0))], TNa[, sum(!(K > 0 & L_coK > 0))], TNa[, sum(!(COMP > 0))], nrow(ngoai), sum(ngoai$ty_VA)))
fwrite(MAU, file.path(DIR_KQ, "rde_mau.csv")); fwrite(ngoai, file.path(DIR_KQ, "rde_tinh_ngoai.csv")); print(MAU); print(ngoai)
print(TNa[tinh %in% ngoai$tinh, .(K = sum(K)), by = .(tinh, nam)][K == 0])
## số DN theo năm (mô tả thiết kế số liệu)
DD <- fread(file.path(DIR_DL, "tinh_dac_diem_nam.csv"), colClasses = list(character = "tinh"))
fwrite(DD[, .(so_DN = sum(so_DN)), by = nam], file.path(DIR_KQ, "rde_so_dn.csv")); print(DD[, .(so_DN = sum(so_DN)), by = nam])

## ---------------- (5) cách đọc năng suất doanh thu ----------------
x <- TN[VAd > 0 & K > 0 & L > 0 & L_coK > 0 & COMP > 0][, Kt := K * L / L_coK]
x[, `:=`(pi = 1 - COMP / VA, lw = log(COMP / L), lnl = fifelse(VA > COMP, log((VA - COMP) / Kt), NA_real_))]
for (v in c("pi", "lw", "lnl")) x[, (paste0("d_", v)) := get(v) - mean(get(v), na.rm = TRUE), by = .(vsic2, nam)]
x[, w := VA / sum(VA), by = .(tinh, nam)]
pv <- x[, .(pi = sum(w * d_pi), lw = sum(w * d_lw), lnl = sum(w[!is.na(d_lnl)] * d_lnl[!is.na(d_lnl)]) / sum(w[!is.na(d_lnl)])), by = .(tinh, nam)]
pv <- pv[, .(pi = mean(pi), lw = mean(lw), lnl = mean(lnl)), by = tinh]
dau <- x[, .(L = sum(L), K = sum(Kt)), by = .(tinh, giai = fcase(nam <= 2016, "d", nam >= 2023, "c"))][!is.na(giai)]
dau <- dcast(dau, tinh ~ giai, value.var = c("L", "K"))[, .(tinh, dL = log(L_c / L_d), dK = log(K_c / K_d))]
tb <- P0[, .(r = mean(r), trong = mean(trong)), by = tinh]
Z <- Reduce(function(a, b) merge(a, b, by = "tinh"), list(tb, pv, dau))
cs <- list(c("trong", "pi"), c("trong", "lw"), c("r", "lnl"), c("lw", "lnl"), c("r", "dL"), c("r", "dK"))
set.seed(SEED); bz <- replicate(B, { i <- sample.int(nrow(Z), replace = TRUE); sapply(cs, function(p) cor(Z[[p[1]]][i], Z[[p[2]]][i])) })
DOC <- data.table(cap = sapply(cs, paste, collapse = "_"), corr = sapply(cs, function(p) cor(Z[[p[1]]], Z[[p[2]]])),
                  lo = apply(bz, 1, quantile, .025), hi = apply(bz, 1, quantile, .975), n = nrow(Z))
fwrite(DOC, file.path(DIR_KQ, "rde_doc_tfpr.csv")); print(r3(DOC))

## ---------------- (6) đặc điểm ban đầu: R2 hiệu chỉnh, R2 ngoài mẫu, BLUP ----------------
X <- fread(file.path(DIR_KQ, "pb_tinh.csv"), colClasses = list(character = "tinh"))
nhom <- list(FDI = "fdi14", "Nhà nước" = "nn14", "Đô thị" = "urban10", "Quy mô" = "lL14", "Khoảng cách" = "lkc", "Cơ cấu ngành" = c("dien_tu", "det_may_da", "thuc_pham"))
## BLUP của trung bình 10 năm của thành phần bền, từ mô hình đã khớp
Hm <- abs(outer(yrs0, yrs0, "-")); lpv <- ifelse(yrs0 >= NAM_CHIA, e0[["lp"]], 1); lav <- ifelse(yrs0 >= NAM_CHIA, e0[["la"]], 1); lev <- ifelse(yrs0 >= NAM_CHIA, e0[["le"]], 1)
Cp <- outer(lpv, lpv) * e0[["sp"]] * e0[["phi_ben"]]^Hm; Cm <- Cp + outer(lav, lav) * e0[["sa"]] * e0[["phi_ngan"]]^Hm + diag(lev^2 * e0[["se"]])
cvec <- colMeans(Cp); Rc <- sweep(R0, 2, colMeans(R0)); blup <- as.vector(Rc %*% solve(Cm, cvec))
tin_cay <- mean(Cp) / mean(Cm)                                                # độ tin cậy của trung bình 10 năm như thước đo phần bền
X <- merge(X, data.table(tinh = rownames(R0), blup = blup), by = "tinh")
r2s <- function(yv, vars) { d <- X[complete.cases(X[, c(yv, vars), with = FALSE])]; f <- reformulate(vars, yv); m <- lm(f, d)
  loo <- sapply(seq_len(nrow(d)), function(k) d[[yv]][k] - predict(lm(f, d[-k]), d[k]))
  c(r2 = summary(m)$r.squared, r2_hc = summary(m)$adj.r.squared, r2_loo = 1 - sum(loo^2) / sum((d[[yv]] - mean(d[[yv]]))^2), n = nrow(d)) }
mh <- list("(1)" = unlist(nhom[1:5]), "(2)" = nhom[[6]], "(3)" = unlist(nhom))
R2 <- rbindlist(lapply(names(mh), function(k) data.table(mo_hinh = k, bien_pt = c("r", "trong", "blup"),
       rbind(r2s("r", mh[[k]]), r2s("trong", mh[[k]]), r2s("blup", mh[[k]])))))
z <- function(v) (v - mean(v, na.rm = TRUE)) / sd(v, na.rm = TRUE)
d <- X[complete.cases(X[, c("blup", unlist(nhom)), with = FALSE])]; d[, (c("blup", unlist(nhom))) := lapply(.SD, z), .SDcols = c("blup", unlist(nhom))]
mb <- lm(reformulate(unlist(nhom), "blup"), d); set.seed(SEED)
bb <- t(replicate(B, { i <- sample.int(nrow(d), replace = TRUE); coef(lm(reformulate(unlist(nhom), "blup"), d[i]))[unlist(nhom)] }))
HB <- data.table(bien = unlist(nhom), he_so = coef(mb)[unlist(nhom)], lo = apply(bb, 2, quantile, .025, na.rm = TRUE), hi = apply(bb, 2, quantile, .975, na.rm = TRUE))
fwrite(R2, file.path(DIR_KQ, "rde_r2.csv")); fwrite(HB, file.path(DIR_KQ, "rde_blup_he_so.csv"))
fwrite(data.table(chi_so = c("tin_cay_tb10", "cor_blup_tb10"), uoc = c(tin_cay, cor(X$blup, X$r))), file.path(DIR_KQ, "rde_blup.csv"))
print(r3(R2)); print(r3(HB)); cat("độ tin cậy trung bình 10 năm:", round(tin_cay, 3), " tương quan BLUP - trung bình:", round(cor(X$blup, X$r), 3), "\n")
