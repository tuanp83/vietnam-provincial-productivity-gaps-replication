## 40_chinh.R -- phân tích chính sau phản biện
##   Rscript R/40_chinh.R [B = 499] [B_nghich_dao = 199]
## Thước đo năng suất tỉnh (TFPR, VA giảm phát theo chỉ số giá ngành cấp 2):
##   tfp_ijt = ln VAd_ijt - s_j ln L_ijt - (1 - s_j) ln K~_ijt   (s_j: trung vị tỷ trọng thù lao trong VA của ngành j)
##   K~ = K * L / L_coK  (vốn quy theo tỷ lệ lao động có ghi vốn trong ô, giả định cùng K/L trong ô)
##   r_it = sum_j w_ijt (tfp_ijt - tfpbar_jt)  [trong ngành]  +  sum_j w_ijt T_jt - trung bình  [cơ cấu ngành; T_jt: mức ngành theo chỉ số đa phương CCD]
## Mô hình thành phần với hệ số tải theo giai đoạn (2013-2018 = 1; 2019-2024 = lambda):
##   C(t,s) = lp_t lp_s sp phi_p^|t-s| + la_t la_s sa phi_a^|t-s| + le_t^2 se 1{t=s}
source("R/00_cau_hinh.R"); suppressPackageStartupMessages({library(data.table); library(parallel)})
a <- commandArgs(TRUE); B <- if (length(a) >= 1) as.integer(a[1]) else 499L; BI <- if (length(a) >= 2) as.integer(a[2]) else 199L
HMAX <- 7L; NAMS <- NAM_DUNG
TN <- fread(file.path(DIR_DL, "tinh_nganh_nam.csv"), colClasses = list(character = c("tinh", "vsic2")))[nam %in% NAMS]
TNc <- fread(file.path(DIR_DL, "tinh_nganh_nam_coso.csv"), colClasses = list(character = c("tinh", "vsic2")))[nam %in% NAMS]
d0 <- fread(file.path(DIR_DL, "tinh_chebien_2013_2024.csv"), colClasses = list(character = "tinh"))[nam %in% NAMS]

## ---------------- thước đo ----------------
do_tfp <- function(tn, nam_bo = integer(0), chan = c(0.15, 0.85), can_bang = TRUE) {
  x <- tn[!nam %in% nam_bo & VAd > 0 & K > 0 & L > 0 & L_coK > 0 & COMP > 0]
  sj <- x[, .(s = pmin(pmax(median(COMP / VA), chan[1]), chan[2])), by = vsic2]
  x <- merge(x, sj, by = "vsic2")[, Kt := K * L / L_coK][, tfp := log(VAd) - s * log(L) - (1 - s) * log(Kt)]
  x[, tbar := mean(tfp), by = .(vsic2, nam)]
  ## mức năng suất của ngành so với điểm tham chiếu chung (chỉ số đa phương kiểu Caves-Christensen-Diewert, không phụ thuộc đơn vị đo):
  ##   T_jt = (mv_jt - mv*_t) - sb_j (ml_jt - ml*_t) - (1 - sb_j) (mk_jt - mk*_t),  sb_j = (s_j + sbar) / 2; m*: trung bình các ngành
  ng <- x[, .(mv = mean(log(VAd)), ml = mean(log(L)), mk = mean(log(Kt)), s = s[1]), by = .(vsic2, nam)]
  sbar <- mean(sj$s); ng[, sb := (s + sbar) / 2]
  ng[, Tj := (mv - mean(mv)) - sb * (ml - mean(ml)) - (1 - sb) * (mk - mean(mk)), by = nam]
  x <- merge(x, ng[, .(vsic2, nam, Tj)], by = c("vsic2", "nam"))
  x[, w := VA / sum(VA), by = .(tinh, nam)]
  p <- x[, .(trong = sum(w * (tfp - tbar)), cocau = sum(w * Tj)), by = .(tinh, nam)]
  p[, cocau := cocau - mean(cocau), by = nam][, trong := trong - mean(trong), by = nam][, r := trong + cocau]
  ny <- uniqueN(p$nam); p <- p[tinh %in% p[, .N, by = tinh][N >= ny - (!can_bang), tinh]]
  list(p = p, sj = sj)
}
do_ols <- function(d, y = "VAd", bo_s = FALSE, nam_bo = integer(0)) {     # hàm sản xuất gộp OLS (đặc tả cũ, VA giảm phát)
  x <- d[!nam %in% nam_bo & get(y) > 0 & K > 0][, `:=`(m = log(get(y)), lK = log(K), lL = log(L))]
  x <- x[tinh %in% x[, .N, by = tinh][N == uniqueN(x$nam), tinh]]
  f <- if (bo_s) lm(m ~ factor(nam) + lK + lL, x) else lm(m ~ factor(nam) + lK + lL + phu_K, x)
  list(p = x[, .(tinh, nam, r = resid(f))], coef = summary(f)$coefficients)
}
## VA giảm phát ở cấp tỉnh cho thước đo OLS
vad <- TN[, .(VAd = sum(VAd)), by = .(tinh, nam)]; d0 <- merge(d0, vad, by = c("tinh", "nam"), all.x = TRUE)

## ---------------- mô hình thành phần với hệ số tải theo giai đoạn ----------------
ma_tran <- function(p, cot = "r") { w <- dcast(p, tinh ~ nam, value.var = cot); R <- as.matrix(w[, -1]); rownames(R) <- w$tinh; R }
C_mau <- function(R, wt = NULL) { if (anyNA(R)) { R <- sweep(R, 2, colMeans(R, na.rm = TRUE)); O <- !is.na(R); R[!O] <- 0; return(crossprod(R) / crossprod(O * 1)) }   # bảng không cân bằng: theo cặp
  R <- sweep(R, 2, colMeans(R)); if (is.null(wt)) crossprod(R) / nrow(R) else crossprod(R * sqrt(wt)) / sum(wt) }
mo_hinh <- function(q, yrs) { sp <- exp(q[1]); sa <- exp(q[2]); se <- exp(q[3]); pp <- plogis(q[4]); pa <- plogis(q[5]) * pp
  lp <- ifelse(yrs >= NAM_CHIA, exp(q[6]), 1); la <- ifelse(yrs >= NAM_CHIA, exp(q[7]), 1); le <- ifelse(yrs >= NAM_CHIA, exp(q[8]), 1)
  H <- abs(outer(yrs, yrs, "-")); outer(lp, lp) * sp * pp^H + outer(la, la) * sa * pa^H + diag(le^2 * se, nrow = length(yrs)) }
khop <- function(C, yrs, phi_p = NULL, fix = NULL, Wt = NULL, la_tu_do = FALSE) {   # mặc định lambda_a = 1 (phương sai thành phần ngắn hạn không đổi giữa hai giai đoạn; theo phản biện RDE)
  if (!la_tu_do && !("7" %in% names(fix))) fix <- c(fix, `7` = 0)   # fix: giá trị cố định cho q[chỉ số] (tên = chỉ số); Wt: trọng số mô-men
  H <- abs(outer(yrs, yrs, "-")); M <- H <= HMAX & upper.tri(H, diag = TRUE)
  if (is.null(Wt)) Wt <- matrix(1, nrow(C), ncol(C))
  dat <- function(q) { if (!is.null(phi_p)) q[4] <- qlogis(min(phi_p, 1 - 1e-9)); if (!is.null(fix)) q[as.integer(names(fix))] <- fix; q }
  obj <- function(q) { q <- dat(q); sum(Wt[M] * (C[M] - mo_hinh(q, yrs)[M])^2) }
  g0 <- mean(diag(C))
  bat <- list(c(log(g0 * .4), log(g0 * .4), log(g0 * .1), qlogis(.97), qlogis(.5), 0, -.4, -.4),
              c(log(g0 * .3), log(g0 * .5), log(g0 * .1), qlogis(.9), qlogis(.4), -.1, -.3, 0),
              c(log(g0 * .5), log(g0 * .3), log(g0 * .1), qlogis(.99), qlogis(.6), 0, 0, 0))
  o <- lapply(bat, function(s) { r <- optim(s, obj, method = "Nelder-Mead", control = list(maxit = 6000, reltol = 1e-13)); optim(r$par, obj, method = "BFGS") })
  k <- which.min(sapply(o, `[[`, "value")); q <- dat(o[[k]]$par)
  sp <- exp(q[1]); sa <- exp(q[2]); se <- exp(q[3]); pp <- plogis(q[4]); pa <- plogis(q[5]) * pp; l2 <- exp(q[6:8])
  v1 <- sp + sa + se; v2 <- l2[1]^2 * sp + l2[2]^2 * sa + l2[3]^2 * se
  c(ty_ben_1 = sp / v1, ty_ben_2 = l2[1]^2 * sp / v2, ty_ngan_1 = sa / v1, ty_ngan_2 = l2[2]^2 * sa / v2,
    phi_ben = pp, phi_ngan = pa, giu_10 = pp^10, ban_ra_ngan = log(.5) / log(pa),
    ty_vben = l2[1]^2, ty_vngan = l2[2]^2, ty_vnam = l2[3]^2, ty_vtong = v2 / v1, Q = o[[k]]$value,
    sp = sp, sa = sa, se = se, lp = l2[1], la = l2[2], le = l2[3])
}
## phần phương sai của trung bình k năm (giai đoạn 2) thuộc thành phần bền
ty_k <- function(e, k) { yrs <- 2024 - (k:1) + 1; H <- abs(outer(yrs, yrs, "-"))
  Cp <- e[["lp"]]^2 * e[["sp"]] * e[["phi_ben"]]^H; Ca <- e[["la"]]^2 * e[["sa"]] * e[["phi_ngan"]]^H; Ce <- diag(e[["le"]]^2 * e[["se"]], nrow = k)
  sum(Cp) / sum(Cp + Ca + Ce) }

## ---------------- bootstrap theo tỉnh, ước lượng lại thước đo trong mỗi lần ----------------
lay_lai <- function(tn, tt) rbindlist(lapply(seq_along(tt), function(j) tn[tinh == tt[j]][, tinh := paste0(tinh, "_", j)]))
chay <- function(ten, tn = TN, nam_bo = integer(0), cot = "r", wt_L = FALSE, Bx = B) {
  f <- function(tnx) { m <- do_tfp(tnx, nam_bo); R <- ma_tran(m$p, cot); yrs <- as.integer(colnames(R))
    wt <- if (wt_L) { lw <- tnx[nam %in% yrs, .(L = sum(L)), by = tinh]; lw$L[match(rownames(R), lw$tinh)] } else NULL
    e <- khop(C_mau(R, wt), yrs); c(e, ty_k1 = ty_k(e, 1), ty_k3 = ty_k(e, 3), ty_k5 = ty_k(e, 5)) }
  e <- f(tn); tt <- unique(do_tfp(tn, nam_bo)$p$tinh)
  bs <- do.call(rbind, mclapply(seq_len(Bx), function(b) { set.seed(SEED + b); tryCatch(f(lay_lai(tn, sample(tt, replace = TRUE))), error = function(err) rep(NA, length(e))) }, mc.cores = LOI))
  colnames(bs) <- names(e); cat(sprintf("%-45s xong\n", ten))
  data.table(dac_ta = ten, so_tinh = length(tt), chi_so = names(e), uoc = e, lo = apply(bs, 2, quantile, .025, na.rm = TRUE), hi = apply(bs, 2, quantile, .975, na.rm = TRUE))
}
KQ <- rbind(chay("Cơ sở: chỉ số chi phí, tổng"), chay("Chỉ số chi phí, trong ngành", cot = "trong"),
            chay("Bỏ 2016", nam_bo = 2016L), chay("Bỏ 2019", nam_bo = 2019L), chay("Bỏ 2017-2019", nam_bo = 2017:2019), chay("Bỏ 2020-2021", nam_bo = 2020:2021),
            chay("Theo nơi đặt cơ sở", tn = TNc), chay("Trọng số lao động", wt_L = TRUE))
fwrite(KQ, file.path(DIR_KQ, "pb_mo_hinh.csv"))
m0 <- do_tfp(TN); P0 <- m0$p; fwrite(P0, file.path(DIR_KQ, "pb_thuoc_do.csv")); fwrite(do_tfp(TNc)$p, file.path(DIR_KQ, "pb_thuoc_do_coso.csv")); fwrite(m0$sj, file.path(DIR_KQ, "pb_ty_trong_ld.csv"))

## thước đo OLS gộp (so sánh) và hệ số hàm sản xuất
ols <- list("OLS gộp, VA giảm phát" = do_ols(d0), "OLS gộp, VA giảm phát, không có s" = do_ols(d0, bo_s = TRUE), "OLS gộp, VA danh nghĩa" = do_ols(d0, y = "VA"))
HS <- rbindlist(lapply(names(ols), function(n) { cf <- ols[[n]]$coef; data.table(dac_ta = n, bien = rownames(cf)[!grepl("factor|Intercept", rownames(cf))],
       he_so = cf[!grepl("factor|Intercept", rownames(cf)), 1], se = cf[!grepl("factor|Intercept", rownames(cf)), 2]) }))
fwrite(HS, file.path(DIR_KQ, "pb_ham_sx.csv"))
OL <- rbindlist(lapply(names(ols), function(n) { R <- ma_tran(ols[[n]]$p); e <- khop(C_mau(R), as.integer(colnames(R))); data.table(dac_ta = n, so_tinh = nrow(R), t(e[c("ty_ben_1", "ty_ben_2", "phi_ben", "giu_10", "ty_vben", "ty_vngan")])) }))
fwrite(OL, file.path(DIR_KQ, "pb_ols.csv"))

## ---------------- nghịch đảo kiểm định cho phi_p (phần bền còn lại sau 10 năm) ----------------
R0 <- ma_tran(P0); yrs0 <- as.integer(colnames(R0)); C0 <- C_mau(R0); e0 <- khop(C0, yrs0); n0 <- nrow(R0)
sinh <- function(e, phi_p) { pp <- phi_p; pa <- e[["phi_ngan"]]; Tn <- length(yrs0)
  lp <- ifelse(yrs0 >= NAM_CHIA, e[["lp"]], 1); la <- ifelse(yrs0 >= NAM_CHIA, e[["la"]], 1); le <- ifelse(yrs0 >= NAM_CHIA, e[["le"]], 1)
  p <- matrix(0, n0, Tn); a <- p; p[, 1] <- rnorm(n0, 0, sqrt(e[["sp"]])); a[, 1] <- rnorm(n0, 0, sqrt(e[["sa"]]))
  for (t in 2:Tn) { p[, t] <- pp * p[, t - 1] + rnorm(n0, 0, sqrt(e[["sp"]] * max(1 - pp^2, 0))); a[, t] <- pa * a[, t - 1] + rnorm(n0, 0, sqrt(e[["sa"]] * (1 - pa^2))) }
  sweep(p, 2, lp, "*") + sweep(a, 2, la, "*") + sweep(matrix(rnorm(n0 * Tn, 0, sqrt(e[["se"]])), n0), 2, le, "*") }
LUOI <- c(0.70, 0.75, 0.80, 0.84, 0.88, 0.92, 0.93, 0.94, 0.95, 0.96, 1.00)
NV <- rbindlist(lapply(LUOI, function(ph) {
  e_r <- khop(C0, yrs0, phi_p = ph); D0 <- e_r[["Q"]] - e0[["Q"]]
  Db <- unlist(mclapply(seq_len(BI), function(b) { set.seed(SEED + 7e4 + round(100 * ph) * 1000 + b); Rs <- sinh(e_r, ph); Cs <- C_mau(Rs)
    tryCatch(khop(Cs, yrs0, phi_p = ph)[["Q"]] - khop(Cs, yrs0)[["Q"]], error = function(err) NA) }, mc.cores = LOI))
  data.table(phi_p = ph, giu_10 = ph^10, D = D0, p = mean(c(Db, D0) >= D0, na.rm = TRUE)) }))
fwrite(NV, file.path(DIR_KQ, "pb_nghich_dao.csv"))

## ---------------- thành phần ngắn hạn và quy mô, mức tập trung ----------------
DD <- fread(file.path(DIR_DL, "tinh_dac_diem_nam.csv"), colClasses = list(character = "tinh"))
vt <- P0[, .(v_ngan = var(r - mean(r))), by = tinh]
dd <- DD[, .(lso_DN = log(mean(so_DN)), hhi = mean(hhi)), by = tinh]; vt <- merge(vt, dd, by = "tinh")
f_nh <- lm(log(v_ngan) ~ lso_DN + hhi, vt); NH <- data.table(bien = names(coef(f_nh)), he_so = coef(f_nh), se = sqrt(diag(vcov(f_nh))), r2 = summary(f_nh)$r.squared, n = nobs(f_nh))
fwrite(NH, file.path(DIR_KQ, "pb_ngan_han.csv"))

## ---------------- hội tụ beta ----------------
w <- P0[, .(r0 = mean(r[nam <= 2016]), r1 = mean(r[nam >= 2023]), rz = mean(r[nam %in% 2019:2020])), by = tinh][, dlt := r1 - r0]
b_ols <- coef(lm(dlt ~ r0, w))[2]; b_iv <- cov(w$dlt, w$rz) / cov(w$r0, w$rz)
fs <- lm(r0 ~ rz, w); F_hc <- { V <- sandwich_hc1 <- function(m) { X <- model.matrix(m); e <- resid(m); n <- nrow(X); k <- ncol(X); s <- solve(crossprod(X)); s %*% crossprod(X * e) %*% s * n / (n - k) }; b <- coef(fs)[2]; (b^2) / V(fs)[2, 2] }
## Anderson-Rubin: với b0 trên lưới, kiểm định hệ số của rz trong hồi quy (dlt - b0 r0) ~ rz (sai số HC1)
ar <- sapply(seq(-3, 4, by = 0.01), function(b0) { m <- lm(I(dlt - b0 * r0) ~ rz, w); X <- model.matrix(m); e <- resid(m); s <- solve(crossprod(X))
  V <- s %*% crossprod(X * e) %*% s * nrow(X) / (nrow(X) - 2); c(b0, (coef(m)[2])^2 / V[2, 2]) })
ar_tap <- ar[1, ar[2, ] <= qchisq(.95, 1)]
## hệ số OLS ngụ ý khi không có hội tụ, từ mô hình đã khớp
Hm <- abs(outer(yrs0, yrs0, "-")); lpv <- ifelse(yrs0 >= NAM_CHIA, e0[["lp"]], 1); lav <- ifelse(yrs0 >= NAM_CHIA, e0[["la"]], 1); lev <- ifelse(yrs0 >= NAM_CHIA, e0[["le"]], 1)
Cm <- outer(lpv, lpv) * e0[["sp"]] * e0[["phi_ben"]]^Hm + outer(lav, lav) * e0[["sa"]] * e0[["phi_ngan"]]^Hm + diag(lev^2 * e0[["se"]]); i0 <- which(yrs0 <= 2016); i1 <- which(yrs0 >= 2023)
v0 <- mean(Cm[i0, i0]); c10 <- mean(Cm[i1, i0]); b_ngu_y <- (c10 - v0) / v0
Cm1 <- Cm; Cm1[] <- 0; set.seed(SEED); bb <- t(replicate(B, { i <- sample.int(nrow(w), replace = TRUE); c(coef(lm(dlt ~ r0, w[i]))[2], cov(w$dlt[i], w$rz[i]) / cov(w$r0[i], w$rz[i])) }))
BT <- data.table(chi_so = c("beta_ols", "beta_iv", "F_hc1", "ar_lo", "ar_hi", "ar_bi_chan", "beta_ngu_y"),
                 uoc = c(b_ols, b_iv, F_hc, min(ar_tap), max(ar_tap), as.numeric(min(ar_tap) <= -2.99 | max(ar_tap) >= 3.99), b_ngu_y),
                 lo = c(quantile(bb[, 1], .025), quantile(bb[, 2], .025), NA, NA, NA, NA, NA), hi = c(quantile(bb[, 1], .975), quantile(bb[, 2], .975), NA, NA, NA, NA, NA))
fwrite(BT, file.path(DIR_KQ, "pb_beta.csv"))

## ---------------- phân tách khác biệt bền: trong ngành và cơ cấu ngành ----------------
tb <- P0[, .(r = mean(r), trong = mean(trong), cocau = mean(cocau)), by = tinh]
PS <- data.table(thanh_phan = c("tong", "trong", "cocau", "hiep_phuong_sai_x2"), v = c(var(tb$r), var(tb$trong), var(tb$cocau), 2 * cov(tb$trong, tb$cocau)))
fwrite(PS, file.path(DIR_KQ, "pb_trong_cocau.csv"))

## ---------------- yếu tố đi kèm (giá trị đầu kỳ) ----------------
Wr <- readRDS(file.path(DIR_DL, "W_tinh.rds")); tam <- data.table(tinh = Wr$ma, x = Wr$tam[, 1], y = Wr$tam[, 2])
kc_km <- function(x1, y1, x2, y2) 6371 * acos(pmin(1, sin(y1 * pi / 180) * sin(y2 * pi / 180) + cos(y1 * pi / 180) * cos(y2 * pi / 180) * cos((x1 - x2) * pi / 180)))
hn <- tam[tinh == "01"]; hcm <- tam[tinh == "79"]; tam[, kc := pmin(kc_km(x, y, hn$x, hn$y), kc_km(x, y, hcm$x, hcm$y))]
dd14 <- DD[nam == 2015, .(tinh, fdi14 = fdi_L, nn14 = nn_L)]   # đầu kỳ = 2015 (tên biến giữ hậu tố 14)
cc <- TN[nam == 2015, .(L = sum(L)), by = .(tinh, nh = fcase(vsic2 %in% c("26", "27"), "dien_tu", vsic2 %in% c("13", "14", "15"), "det_may_da", vsic2 %in% c("10", "11", "12"), "thuc_pham", default = "khac"))]
cc <- dcast(cc[, .(ty = L / sum(L), nh), by = tinh], tinh ~ nh, value.var = "ty", fill = 0)
ce <- fread(file.path(DIR_DL, "controls_census.csv"))[year == 2016][, tinh := sprintf("%02d", as.integer(tinh))]   # 2016: nội suy giữa Tổng điều tra 2009 và 2019
ql <- d0[nam == 2015, .(lL14 = log(L)), by = tinh]
kc_old <- fread(file.path(DIR_KQ, "kc_tinh.csv"), colClasses = list(character = "tinh"))[, .(tinh, rx_tb, vung)]
X <- Reduce(function(a, b) merge(a, b, by = "tinh", all.x = TRUE), list(tb, dd14, cc, ce[, .(tinh, urban10 = urban)], ql, tam[, .(tinh, kc)], kc_old))
## vùng kinh tế - xã hội theo mã tỉnh (đầy đủ 63 tỉnh; bảng cũ kc_tinh.csv thiếu 4 tỉnh ngoài mẫu cũ)
VUNG <- list(TDMNPB = c("02","04","06","08","10","11","12","14","15","17","19","20","24","25"), DBSH = c("01","22","26","27","30","31","33","34","35","36","37"),
             BTBDHMT = c("38","40","42","44","45","46","48","49","51","52","54","56","58","60"), TN = c("62","64","66","67","68"),
             DNB = c("70","72","74","75","77","79"), DBSCL = c("80","82","83","84","86","87","89","91","92","93","94","95","96"))
X[, vung := names(VUNG)[sapply(tinh, function(t) which(sapply(VUNG, function(v) t %in% v)))]]
stopifnot(!anyNA(X$vung), uniqueN(X$vung) == 6)
X[, lkc := log(kc + 10)]; fwrite(X, file.path(DIR_KQ, "pb_tinh.csv"))
nhom <- list(FDI = "fdi14", "Nhà nước" = "nn14", "Đô thị" = "urban10", "Quy mô" = "lL14", "Khoảng cách" = "lkc", "Cơ cấu ngành" = c("dien_tu", "det_may_da", "thuc_pham"))
z <- function(v) (v - mean(v, na.rm = TRUE)) / sd(v, na.rm = TRUE)
hq <- function(yv, vars, data = X) { d <- copy(data)[complete.cases(data[, c(yv, vars), with = FALSE])]; d[, (c(yv, vars)) := lapply(.SD, z), .SDcols = c(yv, vars)]
  m <- lm(reformulate(vars, yv), d); bs <- t(replicate(B, { i <- sample.int(nrow(d), replace = TRUE); coef(lm(reformulate(vars, yv), d[i]))[vars] }))
  data.table(bien = vars, he_so = coef(m)[vars], lo = apply(bs, 2, quantile, .025, na.rm = TRUE), hi = apply(bs, 2, quantile, .975, na.rm = TRUE), r2 = summary(m)$r.squared, n = nobs(m)) }
shapley <- function(yv, nh, data = X) { d <- data[complete.cases(data[, c(yv, unlist(nh)), with = FALSE])]; G <- length(nh); r2 <- function(S) if (!length(S)) 0 else summary(lm(reformulate(unlist(nh[S]), yv), d))$r.squared
  sapply(seq_len(G), function(g) { o <- setdiff(seq_len(G), g); tot <- 0
    for (k in 0:length(o)) { cm <- if (k == 0) list(integer(0)) else combn(o, k, simplify = FALSE); wk <- factorial(k) * factorial(G - k - 1) / factorial(G)
      for (S in cm) tot <- tot + wk * (r2(c(S, g)) - r2(S)) }; tot }) }
set.seed(SEED)
YT <- rbind(cbind(mo_hinh = "(1) đặc điểm đầu kỳ", hq("r", unlist(nhom[1:5]))), cbind(mo_hinh = "(2) cơ cấu ngành", hq("r", nhom[[6]])),
            cbind(mo_hinh = "(3) đầy đủ", hq("r", unlist(nhom))), cbind(mo_hinh = "(4) đầy đủ, năng suất trong ngành", hq("trong", unlist(nhom))))
fwrite(YT, file.path(DIR_KQ, "pb_yeu_to.csv"))
SH <- data.table(nhom = names(nhom), shapley_tong = shapley("r", nhom), shapley_trong = shapley("trong", nhom))
fwrite(SH, file.path(DIR_KQ, "pb_shapley.csv"))
## tiền lương bền và năng suất bền
lu <- DD[is.finite(log(luong)), .(tinh, nam, ll = log(luong))][, ll := ll - mean(ll), by = nam][, .(luong_ben = mean(ll)), by = tinh]
X2 <- merge(tb, lu, by = "tinh"); LU <- data.table(corr = cor(X2$r, X2$luong_ben), he_so = coef(lm(luong_ben ~ r, X2))[2], n = nrow(X2))
fwrite(LU, file.path(DIR_KQ, "pb_luong.csv"))
## thống kê mô tả biến tỉnh
TK <- melt(X[, .(r, trong, cocau, fdi14, nn14, urban10, lL14, kc, dien_tu, det_may_da, thuc_pham, rx_tb)], measure.vars = 1:12)[, .(tb = mean(value, na.rm = TRUE), dlc = sd(value, na.rm = TRUE), n = sum(!is.na(value))), by = variable]
fwrite(TK, file.path(DIR_KQ, "pb_mo_ta.csv"))

options(width = 220); r3 <- function(z) z[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 3) else v)]
print(r3(dcast(KQ[chi_so %in% c("ty_ben_1", "ty_ben_2", "phi_ben", "giu_10", "ban_ra_ngan", "ty_vben", "ty_vngan", "ty_k1", "ty_k3", "ty_k5")], chi_so ~ dac_ta, value.var = "uoc")))
print(r3(KQ[dac_ta == "Cơ sở: chỉ số chi phí, tổng"])); print(r3(OL)); print(r3(HS)); print(r3(NV)); print(r3(NH)); print(r3(BT)); print(r3(PS)); print(r3(YT)); print(r3(SH)); print(r3(LU))
