## 10_phan_tich.R -- khoảng cách năng suất ngành chế biến, chế tạo giữa các tỉnh, 2013-2024
##   Rscript R/10_phan_tich.R [B = 999]
## (1) phần dư năng suất r_it từ hàm sản xuất gộp; (2) độ phân tán giữa tỉnh theo năm và xu hướng;
## (3) mô hình thành phần bền + thành phần ngắn hạn, ước lượng khoảng cách tối thiểu trên tự hiệp phương sai;
## (4) độ bền; (5) các yếu tố đi kèm với khoảng cách bền. Bootstrap theo tỉnh, tối đa 3 lõi.
source("R/00_cau_hinh.R"); suppressPackageStartupMessages({library(data.table); library(parallel)})
B <- if (length(commandArgs(TRUE))) as.integer(commandArgs(TRUE)[1]) else 999L
d0 <- fread(file.path(DIR_DL, "tinh_chebien_2013_2024.csv"), colClasses = list(character = "tinh"))
HMAX <- 8L

## ---------------- phần dư năng suất ----------------
phan_du <- function(d, y = "VA", nam_bo = integer(0), can_bang = TRUE) {
  x <- copy(d)[!nam %in% nam_bo & get(y) > 0 & K > 0][, `:=`(m = log(get(y)), lK = log(K), lL = log(L))]
  ny <- uniqueN(x$nam)
  if (can_bang) x <- x[tinh %in% x[, .N, by = tinh][N == ny, tinh]]
  f <- lm(m ~ factor(nam) + lK + lL + phu_K, x)
  x[, r := resid(f)][, .(tinh, nam, r)][]
}

## ---------------- tự hiệp phương sai theo khoảng cách năm ----------------
## gamma(h) = trung bình theo các cặp năm (t, t+h) của hiệp phương sai giữa các tỉnh; bảng không cân bằng dùng các tỉnh có đủ hai năm
tu_hpp <- function(p, hmax = HMAX) {
  w <- dcast(p, tinh ~ nam, value.var = "r"); R <- as.matrix(w[, -1]); yrs <- as.integer(colnames(R))
  sapply(0:hmax, function(h) { cs <- c()
    for (t in yrs) if ((t + h) %in% yrs) { a <- R[, as.character(t)]; b <- R[, as.character(t + h)]; ok <- !is.na(a) & !is.na(b)
      if (sum(ok) > 10) cs <- c(cs, mean((a[ok] - mean(a[ok])) * (b[ok] - mean(b[ok])))) }
    if (length(cs)) mean(cs) else NA_real_ })
}

## ---------------- mô hình: bền (AR(1), phi_p) + ngắn hạn (AR(1), phi_a) + biến động trong năm ----------------
## gamma(h) = s_p phi_p^h + s_a phi_a^h + s_e 1{h = 0}.  Khoảng cách tối thiểu, trọng số đơn vị, h = 0..HMAX.
khop <- function(g) {
  h <- seq_along(g) - 1
  mo <- function(q) { sp <- exp(q[1]); sa <- exp(q[2]); se <- exp(q[3]); pp <- plogis(q[4]); pa <- plogis(q[5]) * pp
    sp * pp^h + sa * pa^h + se * (h == 0) }
  obj <- function(q) sum((g - mo(q))^2)
  bat <- list(c(log(g[1] * .4), log(g[1] * .3), log(g[1] * .3), qlogis(.95), qlogis(.4)),
              c(log(g[1] * .3), log(g[1] * .4), log(g[1] * .2), qlogis(.99), qlogis(.6)),
              c(log(g[1] * .5), log(g[1] * .2), log(g[1] * .3), qlogis(.9), qlogis(.2)))
  o <- lapply(bat, function(s) optim(s, obj, method = "Nelder-Mead", control = list(maxit = 5000, reltol = 1e-12)))
  q <- o[[which.min(sapply(o, `[[`, "value"))]]$par
  sp <- exp(q[1]); sa <- exp(q[2]); se <- exp(q[3]); pp <- plogis(q[4]); pa <- plogis(q[5]) * pp; tong <- sp + sa + se
  c(ty_ben = sp / tong, ty_ngan = sa / tong, ty_nam = se / tong, phi_ben = pp, phi_ngan = pa,
    ban_ra_ben = log(.5) / log(pp), ban_ra_ngan = log(.5) / log(pa), giu_10nam = pp^10, sd_tong = sqrt(tong))
}

## ---------------- độ phân tán theo năm ----------------
phan_tan <- function(p) { s <- p[, .(sd = sd(r)), by = nam][order(nam)]
  c(setNames(s$sd, paste0("sd_", s$nam)), xu_huong = unname(coef(lm(log(sd) ~ nam, s))[2]),
    dau = mean(s$sd[s$nam <= 2016]), cuoi = mean(s$sd[s$nam >= 2021]), ty_cuoi_dau = mean(s$sd[s$nam >= 2021]) / mean(s$sd[s$nam <= 2016])) }

## ---------------- chạy một đặc tả, với bootstrap theo tỉnh ----------------
chay <- function(ten, ...) {
  p <- phan_du(d0, ...); tt <- unique(p$tinh); g <- split(seq_len(nrow(p)), p$tinh)
  f <- function(pp) c(khop(tu_hpp(pp)), phan_tan(pp)[c("xu_huong", "ty_cuoi_dau")])
  e <- f(p)
  bs <- do.call(rbind, mclapply(seq_len(B), function(b) { set.seed(SEED + b)
    k <- sample(tt, length(tt), replace = TRUE)
    pp <- rbindlist(lapply(seq_along(k), function(j) p[tinh == k[j]][, tinh := paste0(tinh, "_", j)]))
    tryCatch(f(pp), error = function(err) rep(NA_real_, length(e))) }, mc.cores = LOI))
  q <- apply(bs, 2, quantile, c(.025, .975), na.rm = TRUE)
  cat(sprintf("%-40s xong\n", ten))
  list(p = p, e = e, bs = bs,
       tb = data.table(dac_ta = ten, so_tinh = length(tt), chi_so = names(e), uoc = e, lo = q[1, ], hi = q[2, ]))
}
dt <- list(
  "Cơ sở (cân bằng, 2013-2024)"     = list(),
  "Bỏ năm 2015"                      = list(nam_bo = 2015L),
  "Bỏ 2017-2019"                     = list(nam_bo = 2017:2019),
  "Bảng không cân bằng"              = list(can_bang = FALSE))
KQ <- lapply(names(dt), function(n) do.call(chay, c(list(ten = n), dt[[n]])))
names(KQ) <- names(dt)
TB <- rbindlist(lapply(KQ, `[[`, "tb")); fwrite(TB, file.path(DIR_KQ, "kc_mo_hinh.csv"))

## phần bền theo giai đoạn: trung bình hiệp phương sai giữa các năm cách nhau >= 3 năm, trong 2013-2018 và trong 2019-2024
ben_gd <- function(p, nams) { w <- dcast(p[nam %in% nams], tinh ~ nam, value.var = "r"); R <- as.matrix(w[, -1]); k <- ncol(R)
  mean(unlist(lapply(1:k, function(a) lapply(1:k, function(b) if (b - a >= 3) cov(R[, a], R[, b]) else NULL)))) }
ngan_gd <- function(p, nams) mean(p[nam %in% nams, .(v = var(r)), by = nam]$v)
gd <- function(p) { b1 <- ben_gd(p, 2013:2018); b2 <- ben_gd(p, 2019:2024); v1 <- ngan_gd(p, 2013:2018); v2 <- ngan_gd(p, 2019:2024)
  c(ben_dau = b1, ben_cuoi = b2, tong_dau = v1, tong_cuoi = v2, ngan_dau = v1 - b1, ngan_cuoi = v2 - b2, ty_ben = b2 / b1, ty_ngan = (v2 - b2) / (v1 - b1)) }
cs0 <- KQ[[1]]$p; GD0 <- gd(cs0)
gbs2 <- do.call(rbind, mclapply(seq_len(B), function(b) { set.seed(SEED + b); k <- sample(unique(cs0$tinh), replace = TRUE)
  gd(rbindlist(lapply(seq_along(k), function(j) cs0[tinh == k[j]][, tinh := paste0(tinh, "_", j)]))) }, mc.cores = LOI))
fwrite(data.table(chi_so = names(GD0), uoc = GD0, lo = apply(gbs2, 2, quantile, .025, na.rm = TRUE), hi = apply(gbs2, 2, quantile, .975, na.rm = TRUE)),
       file.path(DIR_KQ, "kc_giai_doan.csv"))

## tỉnh không vào bảng cân bằng
cs <- KQ[[1]]$p; bo <- setdiff(unique(d0$tinh), unique(cs$tinh))
fwrite(unique(d0[tinh %in% bo, .(tinh, ten_tinh)]), file.path(DIR_KQ, "kc_tinh_loai.csv"))

## tự hiệp phương sai và khớp mô hình (cơ sở), cho hình
g0 <- tu_hpp(cs); e0 <- KQ[[1]]$e
mo0 <- with(as.list(e0), { tong <- sd_tong^2; h <- 0:HMAX; ty_ben * tong * phi_ben^h + ty_ngan * tong * phi_ngan^h + ty_nam * tong * (h == 0) })
gbs <- do.call(rbind, lapply(seq_len(min(B, 499)), function(b) { set.seed(SEED + b); k <- sample(unique(cs$tinh), replace = TRUE)
  tu_hpp(rbindlist(lapply(seq_along(k), function(j) cs[tinh == k[j]][, tinh := paste0(tinh, "_", j)]))) }))
fwrite(data.table(h = 0:HMAX, gamma = g0, lo = apply(gbs, 2, quantile, .025), hi = apply(gbs, 2, quantile, .975), mo_hinh = mo0), file.path(DIR_KQ, "kc_tu_hpp.csv"))

## độ phân tán theo năm (cơ sở) với khoảng bootstrap
pt0 <- phan_tan(cs); pbs <- do.call(rbind, lapply(seq_len(min(B, 499)), function(b) { set.seed(SEED + b); k <- sample(unique(cs$tinh), replace = TRUE)
  phan_tan(rbindlist(lapply(seq_along(k), function(j) cs[tinh == k[j]][, tinh := paste0(tinh, "_", j)]))) }))
sdn <- grep("^sd_", names(pt0))
fwrite(data.table(nam = as.integer(sub("sd_", "", names(pt0)[sdn])), sd = pt0[sdn], lo = apply(pbs[, sdn], 2, quantile, .025), hi = apply(pbs[, sdn], 2, quantile, .975)),
       file.path(DIR_KQ, "kc_phan_tan.csv"))

## ---------------- yếu tố đi kèm với khoảng cách bền ----------------
## biến kết cục: trung bình phần dư 12 năm của tỉnh (thành phần bền chiếm phần lớn sau khi lấy trung bình)
tb_tinh <- cs[, .(r_tb = mean(r)), by = tinh]
fdi <- fread(file.path(DIR_DL, "tinh_fdi_chebien.csv"), colClasses = list(character = "tinh"))
ph  <- fread(file.path(DIR_DL, "tinh_phan_tich.csv"))[nhom == "che_bien" & nam >= 2021][, tinh := sprintf("%02d", as.integer(tinh))]
ce  <- fread(file.path(DIR_DL, "controls_census.csv"))[year == 2020][, tinh := sprintf("%02d", as.integer(tinh))]   # năm 2020 = Tổng điều tra 1/4/2019
qm  <- d0[, .(lL_tb = mean(log(L)), kl_tb = mean(log(K / L), na.rm = TRUE)), by = tinh]
## phần dư xuất khẩu 2021-2024 (sau năm, log K, log L, phu_K), trung bình theo tỉnh -- chỉ số đầu ra ghi nhận độc lập
xk <- ph[is.finite(log(xk_usd)) & K > 0][, rx := resid(lm(log(xk_usd) ~ factor(nam) + log(K) + log(L) + phu_K))][, .(rx_tb = mean(rx)), by = tinh]
X <- Reduce(function(a, b) merge(a, b, by = "tinh", all.x = TRUE), list(tb_tinh, fdi[, .(fdi = mean(fdi_L)), by = tinh], ce[, .(tinh, urban, minority)], qm, xk))
X <- merge(X, unique(ph[, .(tinh, vung)]), by = "tinh", all.x = TRUE)
X <- merge(X, fread(file.path(DIR_DL, "tinh_co_cau_nganh.csv"), colClasses = list(character = "tinh")), by = "tinh", all.x = TRUE)
fwrite(X, file.path(DIR_KQ, "kc_tinh.csv"))
hq <- function(fm, ten) { m <- lm(fm, X); cf <- coef(m)
  bs <- t(replicate(B, { i <- sample.int(nrow(X), replace = TRUE); unname(coef(lm(fm, X[i]))[names(cf)]) })); colnames(bs) <- names(cf)
  data.table(mo_hinh = ten, bien = names(cf), he_so = cf, lo = apply(bs, 2, quantile, .025, na.rm = TRUE), hi = apply(bs, 2, quantile, .975, na.rm = TRUE),
             r2 = summary(m)$r.squared, n = nobs(m)) }
set.seed(SEED)
YT <- rbind(hq(r_tb ~ fdi, "(1) FDI"), hq(r_tb ~ fdi + urban + lL_tb, "(2) + đô thị, quy mô"),
            hq(r_tb ~ fdi + urban + lL_tb + factor(vung), "(3) + vùng"), hq(r_tb ~ rx_tb, "(4) phần dư xuất khẩu"),
            hq(r_tb ~ dien_tu + det_may_da + thuc_pham, "(4b) cơ cấu ngành"),
            hq(r_tb ~ rx_tb + fdi + urban + lL_tb + factor(vung), "(5) đầy đủ"),
            hq(r_tb ~ rx_tb + fdi + urban + lL_tb + dien_tu + det_may_da + thuc_pham + factor(vung), "(6) đầy đủ + cơ cấu ngành"))
fwrite(YT, file.path(DIR_KQ, "kc_yeu_to.csv"))

options(width = 200); r3 <- function(z) z[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 3) else v)]
print(r3(dcast(TB, chi_so ~ dac_ta, value.var = "uoc"))); print(r3(TB[dac_ta == names(dt)[1]]))
cat("tỉnh loại khỏi bảng cân bằng:", nrow(fread(file.path(DIR_KQ, "kc_tinh_loai.csv"))), "\n")
print(r3(fread(file.path(DIR_KQ, "kc_tu_hpp.csv")))); print(r3(fread(file.path(DIR_KQ, "kc_phan_tan.csv"))))
print(r3(YT[!grepl("vung|Intercept", bien)])); print(r3(fread(file.path(DIR_KQ, "kc_giai_doan.csv"))))
