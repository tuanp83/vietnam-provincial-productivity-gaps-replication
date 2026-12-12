## 30_khong_gian.R -- mô hình thành phần không gian - thời gian của khoảng cách năng suất tỉnh
##   Rscript R/30_khong_gian.R [B_hoan_vi = 999] [B_tham_so = 499]
## Mô hình: r_t = p_t + a_t + e_t,  p_t = phi_p p_{t-1} + G(rho_p) eta_t,  a_t = phi_a a_{t-1} + G(rho_a) nu_t,  e_t ~ (0, s_e I)
##   G(rho) = (I - rho W)^{-1}, W kề cận chuẩn hoá hàng.
## Mô-men: M_A(h) = trung bình theo t của r_t' A r_{t+h} / n, A in {I, Ws = (W + W')/2, W'W}, h = 0..8
##   E M_A(h) = s_p phi_p^h tau_A(rho_p) + s_a phi_a^h tau_A(rho_a) + s_e tau_A(0) 1{h = 0},  tau_A(rho) = tr(G' A G) / n.
## Suy diễn: kiểm định hoán vị (hoán vị nhãn tỉnh, cùng một hoán vị cho mọi năm) cho rho = 0; bootstrap tham số cho khoảng tin cậy.
source("R/00_cau_hinh.R"); suppressPackageStartupMessages({library(data.table); library(spdep); library(parallel)})
a <- commandArgs(TRUE); BP <- if (length(a) >= 1) as.integer(a[1]) else 999L; BB <- if (length(a) >= 2) as.integer(a[2]) else 499L
HMAX <- 7L

## ---------------- số liệu và W ----------------
d0 <- fread(file.path(DIR_DL, "tinh_chebien_2013_2024.csv"), colClasses = list(character = "tinh"))
phan_du <- function(d, them_W = FALSE, Wm = NULL, ma = NULL) {
  x <- d[VA > 0 & K > 0][, `:=`(m = log(VA), lK = log(K), lL = log(L))]; x <- x[tinh %in% x[, .N, by = tinh][N == 12, tinh]]
  if (them_W) { x <- x[order(nam, match(tinh, ma))]
    x[, `:=`(WlK = as.vector(Wm %*% lK[match(ma, tinh)])[match(tinh, ma)], WlL = as.vector(Wm %*% lL[match(ma, tinh)])[match(tinh, ma)]), by = nam]
    x[, r := resid(lm(m ~ factor(nam) + lK + lL + phu_K + WlK + WlL, x))] }
  else x[, r := resid(lm(m ~ factor(nam) + lK + lL + phu_K, x))]
  x[, .(tinh, nam, r)]
}
Wr <- readRDS(file.path(DIR_DL, "W_tinh.rds"))
## thước đo chính sau phản biện: chỉ số chi phí theo ngành, VA giảm phát, 2015-2024 (R/40_chinh.R)
P_all <- fread(file.path(DIR_KQ, "pb_thuoc_do.csv"), colClasses = list(character = "tinh"))
p0 <- P_all[, .(tinh, nam, r)]; ma <- Wr$ma[Wr$ma %in% unique(p0$tinh)]; n <- length(ma)
nbs <- subset(Wr$nb, Wr$ma %in% ma); W <- nb2mat(nbs, style = "W", zero.policy = TRUE)
Wk <- nb2mat(knn2nb(knearneigh(Wr$tam[Wr$ma %in% ma, ], k = 4)), style = "W")
cat("tỉnh:", n, " số thành phần liên thông của đồ thị kề cận:", n.comp.nb(nbs)$nc, "\n")
mat_R <- function(p) as.matrix(dcast(p, tinh ~ nam, value.var = "r")[match(ma, tinh), -1])
R0 <- mat_R(p0); Tn <- ncol(R0)

## ---------------- hàm của W (lưới + spline) ----------------
ham_W <- function(W, luoi = seq(-0.6, 0.95, by = 0.025)) {
  I <- diag(nrow(W)); Ws <- (W + t(W)) / 2; WW <- crossprod(W); n <- nrow(W); M <- I - 1 / n   # M: khử trung bình năm (theo phản biện RDE)
  QI <- M; QW <- M %*% Ws %*% M; QWW <- M %*% WW %*% M
  tab <- t(sapply(luoi, function(r) { G <- solve(I - r * W); GG <- tcrossprod(G); c(I = sum(QI * GG) / n, W = sum(QW * GG) / n, WW = sum(QWW * GG) / n) }))
  list(I = splinefun(luoi, tab[, 1]), W = splinefun(luoi, tab[, 2]), WW = splinefun(luoi, tab[, 3]), mien = range(luoi), A = list(I = I, W = Ws, WW = WW))
}
## mô-men từ ma trận n x T (cột đã khử trung bình theo năm)
mo_men <- function(R, A) { R <- sweep(R, 2, colMeans(R)); n <- nrow(R); Tn <- ncol(R)
  t(sapply(0:HMAX, function(h) sapply(A, function(M) mean(sapply(1:(Tn - h), function(t) sum(R[, t] * (M %*% R[, t + h])) / n))))) }

## ---------------- khớp mô hình ----------------
## tham số q: log s_p, log s_a, log s_e, logit phi_p, logit(phi_a/phi_p), rho_p (tanh-scaled), rho_a
mo_hinh <- function(q, hw) { h <- 0:HMAX
  sp <- exp(q[1]); sa <- exp(q[2]); se <- exp(q[3]); pp <- plogis(q[4]); pa <- plogis(q[5]) * pp
  rp <- hw$mien[1] + diff(hw$mien) * plogis(q[6]); ra <- hw$mien[1] + diff(hw$mien) * plogis(q[7])
  tau0 <- c(hw$I(0), hw$W(0), hw$WW(0))
  cbind(I  = sp * pp^h * hw$I(rp)  + sa * pa^h * hw$I(ra)  + se * tau0[1] * (h == 0),
        W  = sp * pp^h * hw$W(rp)  + sa * pa^h * hw$W(ra)  + se * tau0[2] * (h == 0),
        WW = sp * pp^h * hw$WW(rp) + sa * pa^h * hw$WW(ra) + se * tau0[3] * (h == 0))
}
khop <- function(Mm, hw, co_dinh_ra = NULL) {
  thang <- sqrt(colMeans(Mm^2))                                         # chuẩn hoá ba chuỗi mô-men về cùng thang
  obj <- function(q) { if (!is.null(co_dinh_ra)) q[7] <- co_dinh_ra; sum(sweep(Mm - mo_hinh(q, hw), 2, thang, "/")^2) }
  g0 <- Mm[1, 1]; xp <- function(r) qlogis((r - hw$mien[1]) / diff(hw$mien))
  bat <- list(c(log(g0 * .4), log(g0 * .4), log(g0 * .2), qlogis(.97), qlogis(.5), xp(.3), xp(0)),
              c(log(g0 * .3), log(g0 * .5), log(g0 * .1), qlogis(.9), qlogis(.4), xp(.5), xp(.1)),
              c(log(g0 * .5), log(g0 * .3), log(g0 * .2), qlogis(.99), qlogis(.6), xp(.1), xp(-.1)),
              c(log(g0 * .4), log(g0 * .3), log(g0 * .3), qlogis(.95), qlogis(.3), xp(.6), xp(.2)))
  o <- lapply(bat, function(s) { r <- optim(s, obj, method = "Nelder-Mead", control = list(maxit = 8000, reltol = 1e-12))
    optim(r$par, obj, method = "BFGS", control = list(maxit = 500)) })
  q <- o[[which.min(sapply(o, `[[`, "value"))]]$par; if (!is.null(co_dinh_ra)) q[7] <- co_dinh_ra
  sp <- exp(q[1]); sa <- exp(q[2]); se <- exp(q[3]); pp <- plogis(q[4]); pa <- plogis(q[5]) * pp
  rp <- hw$mien[1] + diff(hw$mien) * plogis(q[6]); ra <- hw$mien[1] + diff(hw$mien) * plogis(q[7])
  vp <- unname(sp * hw$I(rp)); va <- unname(sa * hw$I(ra)); sp <- unname(sp); sa <- unname(sa); se <- unname(se); tong <- vp + va + se
  c(rho_ben = rp, rho_ngan = ra, phi_ben = pp, phi_ngan = pa, ty_ben = vp / tong, ty_ngan = va / tong, ty_nam = se / tong,
    ty_kg_ben = 1 - 1 / unname(hw$I(rp)), ban_ra_ngan = log(.5) / log(pa), s_p = sp, s_a = sa, s_e = se, gia_tri = min(sapply(o, `[[`, "value")))
}
hw <- ham_W(W); M0 <- mo_men(R0, hw$A); E0 <- khop(M0, hw)
print(round(E0, 3))

## ---------------- mô phỏng từ mô hình (cho bootstrap tham số và Monte Carlo) ----------------
I_n <- diag(n)
sinh <- function(e, Wm = W) { Gp <- solve(I_n - e[["rho_ben"]] * Wm); Ga <- solve(I_n - e[["rho_ngan"]] * Wm)
  pp <- e[["phi_ben"]]; pa <- e[["phi_ngan"]]; R <- matrix(0, n, Tn)
  ## khởi đầu dừng: phương sai đổi mới (1 - phi^2) s; với phi = 1 dùng thành phần cố định
  p <- Gp %*% rnorm(n, 0, sqrt(e[["s_p"]])); a <- Ga %*% rnorm(n, 0, sqrt(e[["s_a"]]))
  for (t in 1:Tn) { if (t > 1) { p <- pp * p + Gp %*% rnorm(n, 0, sqrt(e[["s_p"]] * max(1 - pp^2, 0)))
                                   a <- pa * a + Ga %*% rnorm(n, 0, sqrt(e[["s_a"]] * (1 - pa^2))) }
                    R[, t] <- p + a + rnorm(n, 0, sqrt(e[["s_e"]])) }
  R }

## ---------------- kiểm định hoán vị cho rho = 0 ----------------
## thống kê: tỷ số mô-men không gian trung bình theo h (thành phần W / thành phần I); và rho_p khớp lại
tk_hv <- function(M) mean(M[, "W"] / M[, "I"])
hv <- unlist(mclapply(seq_len(BP), function(b) { set.seed(SEED + b); tk_hv(mo_men(R0[sample.int(n), ], hw$A)) }, mc.cores = LOI))
p_hv <- mean(c(hv, tk_hv(M0)) >= tk_hv(M0))
## kiểm định riêng cho từng thành phần: thành phần bền (trung bình 12 năm) và thành phần theo năm (độ lệch quanh trung bình)
lw <- nb2listw(nbs, style = "W"); rb <- rowMeans(R0); rw <- R0 - rb
set.seed(SEED); mc_b <- moran.mc(rb, lw, nsim = 9999); mc_w <- sapply(1:Tn, function(t) moran.test(rw[, t], lw)$estimate[1])
set.seed(SEED); hv_w <- replicate(BP, { pi <- sample.int(n); mean(sapply(1:Tn, function(t) moran.test(rw[pi, t], lw)$estimate[1])) })

## ---------------- bootstrap tham số ----------------
bs <- do.call(rbind, mclapply(seq_len(BB), function(b) { set.seed(SEED + 1e4 + b)
  tryCatch(khop(mo_men(sinh(E0), hw$A), hw), error = function(err) rep(NA_real_, length(E0))) }, mc.cores = LOI))
colnames(bs) <- names(E0)
KG <- data.table(chi_so = names(E0), uoc = E0, lo = apply(bs, 2, quantile, .025, na.rm = TRUE), hi = apply(bs, 2, quantile, .975, na.rm = TRUE),
                 tb_bs = colMeans(bs, na.rm = TRUE))
p_J <- mean(bs[, "gia_tri"] >= E0[["gia_tri"]], na.rm = TRUE)   # kiểm định quá định danh: 27 mô-men, 7 tham số, phân phối của hàm mục tiêu từ bootstrap tham số
KG <- rbind(KG, data.table(chi_so = c("p_qua_dinh_danh"), uoc = p_J, lo = NA, hi = NA, tb_bs = NA))
KG <- rbind(KG, data.table(chi_so = c("p_hoan_vi_chung", "moran_ben", "p_moran_ben", "moran_nam_tb", "p_moran_nam"),
                           uoc = c(p_hv, mc_b$statistic, mc_b$p.value, mean(mc_w), mean(c(hv_w, mean(mc_w)) >= mean(mc_w))), lo = NA, hi = NA, tb_bs = NA))
fwrite(KG, file.path(DIR_KQ, "kg_mo_hinh.csv"))
## mô-men và đường khớp (cho hình)
Mf <- mo_hinh(c(log(E0[["s_p"]]), log(E0[["s_a"]]), log(E0[["s_e"]]), qlogis(min(E0[["phi_ben"]], 1 - 1e-9)), qlogis(E0[["phi_ngan"]] / E0[["phi_ben"]]),
                qlogis((E0[["rho_ben"]] - hw$mien[1]) / diff(hw$mien)), qlogis((E0[["rho_ngan"]] - hw$mien[1]) / diff(hw$mien))), hw)
fwrite(data.table(h = 0:HMAX, M_I = M0[, 1], M_W = M0[, 2], M_WW = M0[, 3], f_I = Mf[, 1], f_W = Mf[, 2], f_WW = Mf[, 3]), file.path(DIR_KQ, "kg_mo_men.csv"))

## ---------------- độ bền ----------------
rb_dt <- function(ten, Rm, hwx) { e <- khop(mo_men(Rm, hwx$A), hwx); data.table(dac_ta = ten, t(e[c("rho_ben", "rho_ngan", "phi_ben", "ty_ben", "ty_kg_ben", "ban_ra_ngan")])) }
hwk <- ham_W(Wk)
pT <- P_all[, .(tinh, nam, r = trong)]
pC <- fread(file.path(DIR_KQ, "pb_thuoc_do_coso.csv"), colClasses = list(character = "tinh"))[tinh %in% ma, .(tinh, nam, r)]
DB <- rbind(rb_dt("Cơ sở (kề cận)", R0, hw), rb_dt("W: 4 tỉnh gần nhất", R0, hwk),
            rb_dt("Năng suất trong ngành", mat_R(pT), hw),
            rb_dt("Theo nơi đặt cơ sở", { Rc <- mat_R(pC); Rc[is.na(Rc)] <- 0; Rc }, hw),
            rb_dt("Chuẩn hóa theo độ lệch chuẩn của tỉnh", { Rs <- sweep(R0, 2, colMeans(R0)); Rs / apply(Rs, 1, sd) }, hw))   # mô-men không gian cần các năm liên tiếp
fwrite(DB, file.path(DIR_KQ, "kg_do_ben.csv"))

## ---------------- Moran của khoảng cách bền: thô, sau cơ cấu ngành, sau vùng ----------------
X <- fread(file.path(DIR_KQ, "pb_tinh.csv"), colClasses = list(character = "tinh"))[match(ma, tinh)]; X[, r_tb := r]
mo <- function(v) { set.seed(SEED); m <- moran.mc(v, lw, nsim = 9999); c(I = unname(m$statistic), EI = -1 / (n - 1), p = m$p.value) }
mo_lm <- function(f) { m <- lm(f, X); t <- lm.morantest(m, lw); set.seed(SEED); mc <- moran.mc(resid(m), lw, nsim = 9999)   # p theo hoán vị như dòng đầu
  c(I = unname(t$estimate[1]), EI = unname(t$estimate[2]), p = mc$p.value) }   # Moran cho phần dư hồi quy (Cliff-Ord)
MN <- rbind(data.table(dac_ta = "Khoảng cách bền (trung bình 10 năm)", t(mo(X$r_tb))),
            data.table(dac_ta = "Phần dư sau cơ cấu ngành", t(mo_lm(r_tb ~ dien_tu + det_may_da + thuc_pham))),
            data.table(dac_ta = "Phần dư sau vùng", t(mo_lm(r_tb ~ factor(vung)))),
            data.table(dac_ta = "Phần dư sau cơ cấu ngành và vùng", t(mo_lm(r_tb ~ dien_tu + det_may_da + thuc_pham + factor(vung)))))
fwrite(MN, file.path(DIR_KQ, "kg_moran.csv"))
## mức giảm Moran khi kiểm soát cơ cấu ngành: kiểm định hoán vị (hoán vị đồng thời cả dòng của tỉnh so với bản đồ)
giam <- function(Xd) { I0 <- moran.test(Xd$r_tb, lw)$estimate[1]; I1 <- lm.morantest(lm(r_tb ~ dien_tu + det_may_da + thuc_pham, Xd), lw)$estimate[1]; unname(I0 - I1) }
g0 <- giam(X); set.seed(SEED); gh <- replicate(9999, giam(X[sample.int(n)]))
fwrite(data.table(giam = g0, tb_hoan_vi = mean(gh), p = mean(c(gh, g0) >= g0), p_mc_dau = mc_b$p.value, p_hv_chung = p_hv), file.path(DIR_KQ, "kg_moran_giam.csv"))
cat("mức giảm Moran:", round(g0, 3), " p hoán vị:", round(mean(c(gh, g0) >= g0), 3), "\n")

## ---------------- hội tụ beta với công cụ không gian ----------------
w <- data.table(tinh = ma, r0 = rowMeans(R0[, c("2015", "2016")]), r1 = rowMeans(R0[, c("2023", "2024")]), rz = rowMeans(R0[, c("2019", "2020")]))
w[, Wr0 := as.vector(W %*% r0)]
iv <- function(i, z) { y <- w$r1[i] - w$r0[i]; x <- w$r0[i]; zz <- w[[z]][i]; cov(y, zz) / cov(x, zz) }
F1 <- function(z) { f <- lm(as.formula(paste("r0 ~", z)), w); summary(f)$fstatistic[1] }
set.seed(SEED); bb <- t(replicate(BB, { i <- sample.int(n, replace = TRUE); c(iv(i, "Wr0"), iv(i, "rz")) }))
BV <- data.table(cong_cu = c("Trung bình láng giềng, 2015-2016", "Năm 2019-2020"), beta = c(iv(1:n, "Wr0"), iv(1:n, "rz")),
                 lo = apply(bb, 2, quantile, .025), hi = apply(bb, 2, quantile, .975), F1 = c(F1("Wr0"), F1("rz")))
fwrite(BV, file.path(DIR_KQ, "kg_beta.csv"))

options(width = 200); r3 <- function(z) z[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 3) else v)]
print(r3(KG)); print(r3(DB)); print(r3(MN)); print(r3(BV))

## ---------------- kiểm tra điều kiện định danh (Phụ lục A): tau_W / tau_I tăng ngặt theo rho ----------------
gl <- seq(-0.6, 0.95, by = 0.01)
fwrite(data.table(W = c("kề cận", "4 tỉnh gần nhất"),
                  tang_ngat = c(all(diff(hw$W(gl) / hw$I(gl)) > 0), all(diff(hwk$W(gl) / hwk$I(gl)) > 0))), file.path(DIR_KQ, "kg_don_dieu.csv"))
