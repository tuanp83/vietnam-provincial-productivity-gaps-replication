## 45_so_huu_quy_mo.R -- (A) tách phần năng suất trong ngành theo khu vực sở hữu; (B) quy mô kinh tế của khoảng cách bền
##   Rscript R/45_so_huu_quy_mo.R [B = 499]
## (A) Với ô tỉnh i - ngành j - năm t và khu vực o (NN: có vốn nước ngoài; TN: trong nước), theta_ijo = tỷ trọng VA của o trong ô:
##   tfp_ij - tbar_j = sum_o theta_o (tfp_ijo - tbar_jo)       [lợi thế của DN khu vực o của tỉnh so với DN cùng khu vực, cùng ngành ở tỉnh khác]
##                   + sum_o theta_o (tbar_jo - tbar_j)        [thành phần sở hữu: tỉnh có nhiều DN thuộc khu vực có năng suất trung bình cao hơn]
##                   + phần dư gộp (log của tổng khác tổng của log; ô con không tính được năng suất)
##   Cộng theo w_ijt như phần trong ngành, trừ trung bình năm; khác biệt bền = trung bình 10 năm; tỷ phần = Cov(phần, trong) / Var(trong).
## (B) Phép tính kế toán: nếu các tỉnh thuộc nhóm một phần tư thấp nhất về năng suất bền đạt mức trung vị, với vốn và lao động giữ nguyên,
##   VA chế biến cả nước (trung bình 2020-2024) cao hơn bao nhiêu phần trăm. Làm cho năng suất tổng và riêng phần trong ngành.
txt <- readLines("R/40_chinh.R"); i <- grep("^## ---------------- mô hình thành phần", txt)
commandArgs <- function(...) character(0); eval(parse(text = txt[1:(i - 1)])); rm(commandArgs)
a <- commandArgs(TRUE); B <- if (length(a) >= 1) as.integer(a[1]) else 499L
TS <- fread(file.path(DIR_DL, "tinh_nganh_sh_nam.csv"), colClasses = list(character = c("tinh", "vsic2")))[nam %in% NAMS]

so_huu <- function(tn, ts) {
  m <- do_tfp(tn); sj <- m$sj; keep <- unique(m$p$tinh)
  x <- tn[VAd > 0 & K > 0 & L > 0 & L_coK > 0 & COMP > 0]
  x <- merge(x, sj, by = "vsic2")[, tfp := log(VAd) - s * log(L) - (1 - s) * log(K * L / L_coK)]
  x[, tbar := mean(tfp), by = .(vsic2, nam)][, w := VA / sum(VA), by = .(tinh, nam)]
  y <- merge(ts[VAd > 0 & K > 0 & L > 0 & L_coK > 0 & COMP > 0], sj, by = "vsic2")[, tfp_o := log(VAd) - s * log(L) - (1 - s) * log(K * L / L_coK)]
  y[, tbar_o := mean(tfp_o), by = .(vsic2, nam, sh)]
  y <- merge(y, x[, .(tinh, vsic2, nam, tbar)], by = c("tinh", "vsic2", "nam"))
  y[, th := VA / sum(VA), by = .(tinh, vsic2, nam)]
  ph <- dcast(y[, .(loi = th * (tfp_o - tbar_o), tp = th * (tbar_o - tbar), sh, tinh, vsic2, nam)], tinh + vsic2 + nam ~ sh, value.var = c("loi", "tp"), fill = 0)
  for (c in c("loi_NN", "loi_TN", "tp_NN", "tp_TN")) if (!c %in% names(ph)) ph[, (c) := 0]
  x <- merge(x, ph, by = c("tinh", "vsic2", "nam"), all.x = TRUE); for (c in c("loi_NN", "loi_TN", "tp_NN", "tp_TN")) x[is.na(get(c)), (c) := 0]
  p <- x[, .(trong = sum(w * (tfp - tbar)), NN = sum(w * loi_NN), TN = sum(w * loi_TN), tp = sum(w * (tp_NN + tp_TN))), by = .(tinh, nam)]
  p[, du := trong - NN - TN - tp]; for (c in c("trong", "NN", "TN", "tp", "du")) p[, (c) := get(c) - mean(get(c)), by = nam]
  p <- p[tinh %in% keep]; b <- p[, lapply(.SD, mean), by = tinh, .SDcols = c("trong", "NN", "TN", "tp", "du")]
  ## chỉ số lợi thế của từng khu vực (trung bình có trọng số VA trong khu vực), cho tỉnh có cả hai khu vực ít nhất 8 năm
  ad <- y[, .(adv = sum(VA * (tfp_o - tbar_o)) / sum(VA)), by = .(tinh, nam, sh)][, adv := adv - mean(adv), by = .(nam, sh)]
  ad <- dcast(ad[tinh %in% keep], tinh + nam ~ sh, value.var = "adv")[!is.na(NN) & !is.na(TN)]
  ad <- ad[tinh %in% ad[, .N, by = tinh][N >= 8, tinh], .(NN = mean(NN), TN = mean(TN)), by = tinh]
  ad <- merge(ad, m$p[, .(r = mean(r)), by = tinh], by = "tinh")
  phu <- x[tinh %in% keep, sum(VA * (loi_NN != 0 | loi_TN != 0 | tp_NN != 0 | tp_TN != 0))] / x[tinh %in% keep, sum(VA)]
  v <- var(b$trong)
  c(sh_NN = cov(b$NN, b$trong) / v, sh_TN = cov(b$TN, b$trong) / v, sh_tp = cov(b$tp, b$trong) / v, sh_du = cov(b$du, b$trong) / v,
    cor_NN_TN = cor(ad$NN, ad$TN), cor_TN_r = cor(ad$TN, ad$r), cor_NN_r = cor(ad$NN, ad$r), n_hai = nrow(ad), phu_VA = phu)
}
quy_mo <- function(tn) {
  m <- do_tfp(tn); b <- m$p[, .(r = mean(r), trong = mean(trong)), by = tinh]
  va <- tn[nam >= 2020, .(VA = sum(VA) / uniqueN(nam)), by = tinh]; tong <- sum(va$VA); b <- merge(b, va, by = "tinh")
  g <- function(col) { z <- b[[col]]; q1 <- quantile(z, .25); md <- median(z); i <- z <= q1
    c(sum(b$VA[i] * (exp(md - z[i]) - 1)) / tong, sum(b$VA[i]) / tong) }
  gt <- g("r"); gw <- g("trong")
  c(tang_tong = gt[1], tang_trong = gw[1], ty_VA_nhom = gt[2], ty_VA_nhom_trong = gw[2], tang_nhom = gt[1] / gt[2], tang_nhom_trong = gw[1] / gw[2])
}
lay2 <- function(tt) { f <- function(d) rbindlist(lapply(seq_along(tt), function(j) d[tinh == tt[j]][, tinh := paste0(tinh, "_", j)])); list(f(TN), f(TS)) }
e1 <- so_huu(TN, TS); e2 <- quy_mo(TN); print(round(e1, 3)); print(round(e2, 4))
tt <- unique(do_tfp(TN)$p$tinh)
bs <- do.call(rbind, mclapply(seq_len(B), function(b) { set.seed(SEED + 9e4 + b); d <- lay2(sample(tt, replace = TRUE))
  tryCatch(c(so_huu(d[[1]], d[[2]]), quy_mo(d[[1]])), error = function(err) rep(NA, length(e1) + length(e2))) }, mc.cores = LOI))
e <- c(e1, e2); colnames(bs) <- names(e)
KQ <- data.table(chi_so = names(e), uoc = e, lo = apply(bs, 2, quantile, .025, na.rm = TRUE), hi = apply(bs, 2, quantile, .975, na.rm = TRUE), so_lan = colSums(!is.na(bs)))
fwrite(KQ, file.path(DIR_KQ, "pb_so_huu_quy_mo.csv")); print(KQ[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 3) else v)])
