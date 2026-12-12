## 43_bang_hinh_pb.R -- bảng, hình, số cho bản sửa theo phản biện (đọc ket_qua/pb_*.csv, kg_*.csv); ghi ban_thao/*.tex, so_pb.tex
txt <- readLines("R/40_chinh.R"); i <- grep("^## ---------------- bootstrap theo tỉnh", txt)
commandArgs <- function(...) c("1", "1"); eval(parse(text = txt[1:(i - 1)])); rm(commandArgs)
suppressPackageStartupMessages(library(sf))
BT <- "ban_thao"
so  <- function(x, k = 2) ifelse(is.na(x), "--", sub("^-", "$-$", formatC(ifelse(abs(x) < 0.5 * 10^(-k), 0, x), format = "f", digits = k, decimal.mark = ",")))
kc  <- function(lo, hi, k = 2) sprintf("[%s; %s]", so(lo, k), ifelse(!is.na(hi) & hi > 100, "$>$100", so(hi, k)))
pc  <- function(x) round(100 * x)
ghi <- function(x, tep) writeLines(x, file.path(BT, tep), useBytes = TRUE)
L <- character(0); them <- function(ten, gt) { stopifnot(!grepl("[0-9]", ten)); L <<- c(L, sprintf("\\newcommand{\\%s}{%s}", ten, gt)) }
rd <- function(f) { d <- suppressWarnings(fread(file.path(DIR_KQ, f), colClasses = list(character = "tinh"))); for (c in intersect(c("uoc", "lo", "hi"), names(d))) if (is.character(d[[c]])) set(d, j = c, value = as.numeric(d[[c]])); d }
KQ <- rd("pb_mo_hinh.csv"); OL <- rd("pb_ols.csv"); HS <- rd("pb_ham_sx.csv"); NV <- rd("pb_nghich_dao.csv"); NH <- rd("pb_ngan_han.csv")
BTA <- rd("pb_beta.csv"); PS <- rd("pb_trong_cocau.csv"); YT <- rd("pb_yeu_to.csv"); SH <- rd("pb_shapley.csv"); LU <- rd("pb_luong.csv"); TK <- rd("pb_mo_ta.csv")
SJ <- rd("pb_ty_trong_ld.csv"); KG <- rd("kg_mo_hinh.csv"); KDB <- rd("kg_do_ben.csv"); MN <- rd("kg_moran.csv"); BV <- rd("kg_beta.csv"); MM <- rd("kg_mo_men.csv")
MP <- rd("kg_mo_phong.csv"); KV <- rd("pb_vung.csv"); P0 <- rd("pb_thuoc_do.csv"); X <- rd("pb_tinh.csv")
co <- "Cơ sở: chỉ số chi phí, tổng"; tr <- "Chỉ số chi phí, trong ngành"
g <- function(d, c, col = "uoc") KQ[dac_ta == d & chi_so == c][[col]]
k <- function(c, col = "uoc") KG[chi_so == c][[col]]
b <- function(c, col = "uoc") BTA[chi_so == c][[col]]
v <- function(c, col = "uoc") KV[chi_so == c][[col]]

## ---- Bảng số liệu theo năm (2015-2024) ----
d0 <- fread(file.path(DIR_DL, "tinh_chebien_2013_2024.csv"), colClasses = list(character = "tinh"))[nam %in% NAMS]
TNa <- fread(file.path(DIR_DL, "tinh_nganh_nam.csv"))[nam %in% NAMS, .(VAd = sum(VAd)), by = nam]
mt <- d0[, .(VA = sum(VA) / 1e6, L = sum(L) / 1e6, K = sum(K, na.rm = TRUE) / 1e6, phu = weighted.mean(phu_K, L)), by = nam][order(nam)]
mt <- merge(mt, TNa[, .(nam, VAd = VAd / 1e6)], by = "nam")
x <- c("\\begin{tabular}{lrrrrr}", "\\toprule", "Năm & VA giá hiện hành & VA giá 2010 & Lao động & Vốn cố định ròng & Tỷ trọng lao động\\\\",
       " & (nghìn tỷ đồng) & (nghìn tỷ đồng) & (triệu người) & (nghìn tỷ đồng) & có ghi vốn\\\\", "\\midrule")
for (i in seq_len(nrow(mt))) x <- c(x, sprintf("%d & %s & %s & %s & %s & %s\\\\", mt$nam[i], format(round(mt$VA[i]), big.mark = "."), format(round(mt$VAd[i]), big.mark = "."),
                                               so(mt$L[i]), format(round(mt$K[i]), big.mark = "."), so(mt$phu[i])))
ghi(c(x, "\\bottomrule", "\\end{tabular}"), "bang_so_lieu.tex")

## ---- Bảng hàm sản xuất và tỷ trọng thù lao ----
hs <- function(d, bi) { r <- HS[dac_ta == d & bien == bi]; if (nrow(r)) sprintf("%s (%s)", so(r$he_so), so(r$se)) else "--" }
dd <- unique(HS$dac_ta)
x <- c("\\begin{tabular}{lccc}", "\\toprule", paste0(" & ", paste(sprintf("(%d)", seq_along(dd)), collapse = " & "), "\\\\"), "\\midrule",
       paste0("Log vốn ($\\beta_K$) & ", paste(sapply(dd, hs, "lK"), collapse = " & "), "\\\\"),
       paste0("Log lao động ($\\beta_L$) & ", paste(sapply(dd, hs, "lL"), collapse = " & "), "\\\\"),
       paste0("Tỷ trọng lao động có ghi vốn ($\\gamma$) & ", paste(sapply(dd, hs, "phu_K"), collapse = " & "), "\\\\"),
       paste0("VA & giảm phát & giảm phát & danh nghĩa\\\\"), paste0("Tỷ trọng thành phần bền, 2015--2019 & ", paste(so(OL$ty_ben_1), collapse = " & "), "\\\\"),
       paste0("Tỷ trọng thành phần bền, 2020--2024 & ", paste(so(OL$ty_ben_2), collapse = " & "), "\\\\"), "\\bottomrule", "\\end{tabular}")
ghi(x, "bang_ham_sx.tex")
them("sjMin", so(min(SJ$s))); them("sjMax", so(max(SJ$s))); them("sjTv", so(median(SJ$s))); them("nNganh", nrow(SJ))
them("bK", so(HS[dac_ta == dd[1] & bien == "lK", he_so])); them("bL", so(HS[dac_ta == dd[1] & bien == "lL", he_so]))
them("tyBenOLSmot", so(OL$ty_ben_1[1])); them("tyBenOLShai", so(OL$ty_ben_2[1]))

## ---- Bảng mô hình thành phần ----
hang <- c(ty_ben_1 = "Tỷ trọng thành phần bền, 2015--2019", ty_ben_2 = "Tỷ trọng thành phần bền, 2020--2024", phi_ben = "Tự hồi quy, thành phần bền ($\\phi_p$)",
          phi_ngan = "Tự hồi quy, thành phần ngắn hạn ($\\phi_a$)", ban_ra_ngan = "Chu kỳ bán rã thành phần ngắn hạn (năm)",
          ty_vben = "Tỷ số phương sai thành phần bền, 2020--24 / 2015--19",
          ty_k3 = "Tỷ trọng bền trong phương sai của trung bình 3 năm, 2022--2024", ty_k5 = "Tỷ trọng bền trong phương sai của trung bình 5 năm, 2020--2024")
x <- c("\\begin{tabular}{lrlrl}", "\\toprule", " & \\multicolumn{2}{c}{(1) Tổng} & \\multicolumn{2}{c}{(2) Trong ngành}\\\\",
       "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5} Tham số & ước lượng & khoảng 95\\% & ước lượng & khoảng 95\\%\\\\", "\\midrule")
for (c in names(hang)) { x <- c(x, sprintf("%s & %s & %s & %s & %s\\\\", hang[c], so(g(co, c)), if (c %in% c("phi_ben")) "xem dưới" else kc(g(co, c, "lo"), g(co, c, "hi")),
                                         so(g(tr, c)), if (c %in% c("phi_ben")) "" else kc(g(tr, c, "lo"), g(tr, c, "hi")))) }
nv_tap <- NV[p > 0.05]; them("giuLo", so(min(nv_tap$giu_10))); them("phiLo", so(min(nv_tap$phi_p)))
x <- c(x, "\\midrule", sprintf("Phần thành phần bền còn lại sau 10 năm, tập không bị bác bỏ (mức 5\\%%) & \\multicolumn{2}{l}{[%s; 1,00]} & & \\\\", so(min(nv_tap$giu_10))),
       "\\bottomrule", "\\end{tabular}")
ghi(x, "bang_mo_hinh.tex")
## bảng nghịch đảo kiểm định (phụ lục)
x <- c("\\begin{tabular}{rrrr}", "\\toprule", "$\\phi_p$ & Phần còn lại sau 10 năm & Thống kê $D$ & Giá trị $p$\\\\", "\\midrule")
for (i in seq_len(nrow(NV))) x <- c(x, sprintf("%s & %s & %s & %s\\\\", so(NV$phi_p[i], 3), so(NV$giu_10[i]), so(NV$D[i], 3), so(NV$p[i], 3)))
ghi(c(x, "\\bottomrule", "\\end{tabular}"), "bang_nghich_dao.tex")
them("tyBenMot", pc(g(co, "ty_ben_1"))); them("tyBenHai", pc(g(co, "ty_ben_2"))); them("tyBenMotKC", sprintf("[%d; %d]", pc(g(co, "ty_ben_1", "lo")), pc(g(co, "ty_ben_1", "hi"))))
them("tyBenHaiKC", sprintf("[%d; %d]", pc(g(co, "ty_ben_2", "lo")), pc(g(co, "ty_ben_2", "hi"))))
them("tyBenTrongMot", pc(g(tr, "ty_ben_1"))); them("tyBenTrongHai", pc(g(tr, "ty_ben_2")))
them("vBen", so(g(co, "ty_vben"))); them("vBenKC", kc(g(co, "ty_vben", "lo"), g(co, "ty_vben", "hi"))); them("vNgan", so(g(co, "ty_vngan"))); them("vNganKC", kc(g(co, "ty_vngan", "lo"), g(co, "ty_vngan", "hi")))
them("vTong", so(g(co, "ty_vtong"))); them("vTongKC", kc(g(co, "ty_vtong", "lo"), g(co, "ty_vtong", "hi")))
them("banRa", so(g(co, "ban_ra_ngan"), 1)); them("banRaKC", kc(g(co, "ban_ra_ngan", "lo"), g(co, "ban_ra_ngan", "hi"), 1))
them("tyKmot", pc(g(co, "ty_k1"))); them("tyKba", pc(g(co, "ty_k3"))); them("tyKnam", pc(g(co, "ty_k5")))
## độ bền mô hình thời gian
vn <- function(v) ifelse(is.finite(v) & v > 100, "$>$100", so(v))
dts <- setdiff(unique(KQ$dac_ta), co)
x <- c("\\begin{tabular}{lrrrr}", "\\toprule", "Đặc tả & Số tỉnh & Bền 2015--19 & Bền 2020--24 & Phương sai bền 20--24/15--19\\\\", "\\midrule")
for (d in c(co, dts)) x <- c(x, sprintf("%s & %d & %s & %s & %s\\\\", d, KQ[dac_ta == d, so_tinh][1], so(g(d, "ty_ben_1")), so(g(d, "ty_ben_2")), so(g(d, "ty_vben"))))
for (i in seq_len(nrow(OL))) x <- c(x, sprintf("%s & %d & %s & %s & %s\\\\", OL$dac_ta[i], OL$so_tinh[i], so(OL$ty_ben_1[i]), so(OL$ty_ben_2[i]), so(OL$ty_vben[i])))
ghi(c(x, "\\bottomrule", "\\end{tabular}"), "bang_do_ben.tex")
them("tyBenMin", pc(min(KQ[chi_so == "ty_ben_2", uoc]))); them("tyBenMax", pc(max(KQ[chi_so == "ty_ben_2", uoc])))
them("vBenMin", so(min(KQ[chi_so == "ty_vben", uoc]))); them("vBenMax", so(max(KQ[chi_so == "ty_vben", uoc])))

## ---- Bảng không gian ----
cs <- c(rho_ben = "Phụ thuộc không gian, thành phần bền ($\\rho_p$)", rho_ngan = "Phụ thuộc không gian, thành phần ngắn hạn ($\\rho_a$)",
        ty_ben = "Tỷ trọng thành phần bền", ty_kg_ben = "Phần phương sai thành phần bền do cấu trúc không gian")
x <- c("\\begin{tabular}{lrl}", "\\toprule", "Tham số & Ước lượng & Khoảng 95\\% (bootstrap tham số)\\\\", "\\midrule")
for (c in names(cs)) x <- c(x, sprintf("%s & %s & %s\\\\", cs[c], so(k(c)), kc(k(c, "lo"), k(c, "hi"))))
x <- c(x, "\\midrule", sprintf("Kiểm định hoán vị chung, $\\rho_p=\\rho_a=0$ (giá trị $p$) & %s & \\\\", so(k("p_hoan_vi_chung"), 3)),
       sprintf("Kiểm định quá định danh, 24 mô-men, 7 tham số (giá trị $p$) & %s & \\\\", so(k("p_qua_dinh_danh"), 3)), "\\bottomrule", "\\end{tabular}")
ghi(x, "bang_kg_mo_hinh.tex")
x <- c("\\begin{tabular}{lrrr}", "\\toprule", "Đại lượng & Moran's $I$ & $\\E[I]$ dưới $H_0$ & Giá trị $p$\\\\", "\\midrule")
for (i in seq_len(nrow(MN))) x <- c(x, sprintf("%s & %s & %s & %s\\\\", MN$dac_ta[i], so(MN$I[i], 3), so(MN$EI[i], 3), ifelse(MN$p[i] < 0.001, "$<$0,001", so(MN$p[i], 3))))
x <- c(x, sprintf("Độ lệch theo năm quanh trung bình tỉnh (trung bình các năm) & %s & & %s\\\\", so(k("moran_nam_tb"), 3), so(k("p_moran_nam"), 3)))
MG0 <- fread(file.path(DIR_KQ, "kg_moran_giam.csv")); x <- c(x, "\\midrule", sprintf("Mức giảm khi kiểm soát cơ cấu ngành (dòng 1 trừ dòng 2) & %s & & %s\\\\", so(MG0$giam, 3), so(MG0$p, 3)))
ghi(c(x, "\\bottomrule", "\\end{tabular}"), "bang_kg_moran.tex")
x <- c("\\begin{tabular}{lrrrr}", "\\toprule", "Đặc tả & $\\rho_p$ & $\\rho_a$ & Tỷ trọng bền & Phần bền do cấu trúc không gian\\\\", "\\midrule")
for (i in seq_len(nrow(KDB))) x <- c(x, sprintf("%s & %s & %s & %s & %s\\\\", KDB$dac_ta[i], so(KDB$rho_ben[i]), so(KDB$rho_ngan[i]), so(KDB$ty_ben[i]), so(KDB$ty_kg_ben[i])))
ghi(c(x, "\\bottomrule", "\\end{tabular}"), "bang_kg_do_ben.tex")
x <- c("\\begin{tabular}{lrr}", "\\toprule", paste0("Đại lượng & ", paste(sprintf("$\\rho_p=%s$", sub(",", "{,}", so(MP$rho_that))), collapse = " & "), "\\\\"), "\\midrule",
       paste0("Trung bình $\\hat\\rho_p$ & ", paste(so(MP$tb_rho_ben, 3), collapse = " & "), "\\\\"), paste0("Độ lệch chuẩn $\\hat\\rho_p$ & ", paste(so(MP$dlc_rho_ben, 3), collapse = " & "), "\\\\"),
       paste0("Trung bình $\\hat\\rho_a$ (thật ", so(k("rho_ngan")), ") & ", paste(so(MP$tb_rho_ngan, 3), collapse = " & "), "\\\\"),
       paste0("Tỷ lệ bác bỏ, kiểm định hoán vị mức 5\\% & ", paste(so(MP$ty_le_bac_bo, 3), collapse = " & "), "\\\\"), "\\bottomrule", "\\end{tabular}")
ghi(x, "bang_kg_mo_phong.tex")
them("rhoP", so(k("rho_ben"))); them("rhoPKC", kc(k("rho_ben", "lo"), k("rho_ben", "hi"))); them("rhoA", so(k("rho_ngan"))); them("rhoAKC", kc(k("rho_ngan", "lo"), k("rho_ngan", "hi")))
them("pHV", so(k("p_hoan_vi_chung"), 3)); them("pJ", so(k("p_qua_dinh_danh"), 2)); them("moranBen", so(MN$I[1])); them("pMoranBen", so(MN$p[1], 3))
them("moranNam", so(k("moran_nam_tb"), 3)); them("pMoranNam", so(k("p_moran_nam"), 2)); them("EI", so(MN$EI[1], 3))
them("moranCC", so(MN$I[2])); them("pMoranCC", so(MN$p[2], 3)); them("moranV", so(MN$I[3])); them("pMoranV", so(MN$p[3], 3)); them("moranCCV", so(MN$I[4])); them("pMoranCCV", so(MN$p[4], 3))
them("mpKgLap", MP$so_lan[1]); them("mpKgCo", so(MP[rho_that == 0, ty_le_bac_bo], 3)); them("mpKgLuc", so(MP[rho_that > 0, ty_le_bac_bo], 3))
them("mpKgTb", so(MP[rho_that > 0, tb_rho_ben])); them("mpKgSd", so(MP[rho_that > 0, dlc_rho_ben])); them("mpKgRa", so(MP[rho_that > 0, tb_rho_ngan])); them("mpKgRaKhong", so(MP[rho_that == 0, tb_rho_ngan]))
them("rhoPmin", so(min(KDB$rho_ben))); them("rhoPmax", so(max(KDB$rho_ben))); them("nTinhKG", sum(!is.na(match(unique(P0$tinh), readRDS(file.path(DIR_DL, "W_tinh.rds"))$ma))))

## ---- Bảng vùng ----
x <- c("\\begin{tabular}{lrrrr}", "\\toprule", " & \\multicolumn{2}{c}{Thành phần bền} & \\multicolumn{2}{c}{Thành phần ngắn hạn}\\\\",
       "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5} Phần & 2015--2019 & 2020--2024 & 2015--2019 & 2020--2024\\\\", "\\midrule")
for (p in c("giua", "trong_vung")) x <- c(x, sprintf("%s & %s & %s & %s & %s\\\\", if (p == "giua") "Giữa sáu vùng" else "Giữa các tỉnh trong cùng vùng",
                                                   so(v(paste0(p, "_ben_1")), 3), so(v(paste0(p, "_ben_2")), 3), so(v(paste0(p, "_ngan_1")), 3), so(v(paste0(p, "_ngan_2")), 3)))
ghi(c(x, "\\bottomrule", "\\end{tabular}"), "bang_vung.tex")



## ---- Bảng yếu tố đi kèm ----
nb <- c(fdi14 = "Tỷ trọng lao động FDI, 2015", nn14 = "Tỷ trọng lao động DN nhà nước, 2015", urban10 = "Tỷ lệ dân số đô thị, 2016", lL14 = "Log lao động chế biến, 2015",
        lkc = "Log khoảng cách tới Hà Nội hoặc TP HCM", dien_tu = "Tỷ trọng lao động điện tử, 2015", det_may_da = "Tỷ trọng lao động dệt, may, da giày, 2015", thuc_pham = "Tỷ trọng lao động thực phẩm, đồ uống, 2015")
mh <- unique(YT$mo_hinh)
x <- c(sprintf("\\begin{tabular}{l%s}", strrep("c", length(mh))), "\\toprule", paste0(" & ", paste(sprintf("(%d)", seq_along(mh)), collapse = " & "), "\\\\"),
       paste0("Biến phụ thuộc & ", paste(ifelse(grepl("trong ngành", mh), "trong ngành", "tổng"), collapse = " & "), "\\\\"), "\\midrule")
for (bb in names(nb)) { h1 <- sapply(mh, function(m) { r <- YT[mo_hinh == m & bien == bb]; if (nrow(r)) so(r$he_so) else "" }); h2 <- sapply(mh, function(m) { r <- YT[mo_hinh == m & bien == bb]; if (nrow(r)) kc(r$lo, r$hi) else "" })
  x <- c(x, paste0(nb[bb], " & ", paste(h1, collapse = " & "), "\\\\"), paste0(" & ", paste(sprintf("{\\scriptsize %s}", h2), collapse = " & "), "\\\\")) }
x <- c(x, "\\midrule", paste0("$R^2$ & ", paste(sapply(mh, function(m) so(YT[mo_hinh == m, r2][1])), collapse = " & "), "\\\\"),
       paste0("Số tỉnh & ", paste(sapply(mh, function(m) YT[mo_hinh == m, n][1]), collapse = " & "), "\\\\"), "\\bottomrule", "\\end{tabular}")
R2x <- fread(file.path(DIR_KQ, "rde_r2.csv")); HBx <- fread(file.path(DIR_KQ, "rde_blup_he_so.csv"))
r2c <- function(c) c(R2x[mo_hinh == "(1)" & bien_pt == "r"][[c]], R2x[mo_hinh == "(2)" & bien_pt == "r"][[c]], R2x[mo_hinh == "(3)" & bien_pt == "r"][[c]], R2x[mo_hinh == "(3)" & bien_pt == "trong"][[c]], R2x[mo_hinh == "(3)" & bien_pt == "blup"][[c]])
## thêm cột (5): biến phụ thuộc là BLUP của thành phần bền
x[grep("^ & \\(1\\)", x)] <- sub("\\\\\\\\$", " & (5)\\\\\\\\", x[grep("^ & \\(1\\)", x)])
x <- sub("^\\\\begin\\{tabular\\}\\{l(c+)\\}", "\\\\begin{tabular}{l\\1c}", x)
x[grep("^Biến phụ thuộc", x)] <- sub("\\\\\\\\$", " & BLUP bền\\\\\\\\", x[grep("^Biến phụ thuộc", x)])
for (bb in names(nb)) { i1 <- grep(paste0("^", gsub("([().])", "\\\\\\1", nb[bb]), " &"), x); r <- HBx[bien == bb]
  x[i1] <- sub("\\\\\\\\$", paste0(" & ", so(r$he_so), "\\\\\\\\"), x[i1]); x[i1 + 1] <- sub("\\\\\\\\$", paste0(" & {\\\\scriptsize ", kc(r$lo, r$hi), "}\\\\\\\\"), x[i1 + 1]) }
i2 <- grep("^\\$R\\^2\\$", x); x[i2] <- paste0("$R^2$ & ", paste(so(r2c("r2")), collapse = " & "), "\\\\")
x <- append(x, c(paste0("$R^2$ hiệu chỉnh & ", paste(so(r2c("r2_hc")), collapse = " & "), "\\\\"), paste0("$R^2$ ngoài mẫu (bỏ từng tỉnh) & ", paste(so(r2c("r2_loo")), collapse = " & "), "\\\\")), after = i2)
i3 <- grep("^Số tỉnh", x); x[i3] <- sub("\\\\\\\\$", " & 60\\\\\\\\", x[i3])
ghi(x, "bang_yeu_to.tex")
x <- c("\\begin{tabular}{lrr}", "\\toprule", "Nhóm biến & Đóng góp vào $R^2$, năng suất tổng & Đóng góp vào $R^2$, năng suất trong ngành\\\\", "\\midrule")
for (i in seq_len(nrow(SH))) x <- c(x, sprintf("%s & %s & %s\\\\", SH$nhom[i], so(SH$shapley_tong[i]), so(SH$shapley_trong[i])))
x <- c(x, "\\midrule", sprintf("Tổng & %s & %s\\\\", so(sum(SH$shapley_tong)), so(sum(SH$shapley_trong))))
ghi(c(x, "\\bottomrule", "\\end{tabular}"), "bang_shapley.tex")
sh <- function(n, c = "shapley_tong") SH[nhom == n][[c]]
them("shQM", so(sh("Quy mô"))); them("shCC", so(sh("Cơ cấu ngành"))); them("shFDI", so(sh("FDI"))); them("shTong", so(sum(SH$shapley_tong)))
them("shCCtrong", so(sh("Cơ cấu ngành", "shapley_trong"))); them("shQMtrong", so(sh("Quy mô", "shapley_trong")))
ps <- function(t) PS[thanh_phan == t, v]; them("psTrong", pc(ps("trong") / ps("tong"))); them("psCoCau", pc(ps("cocau") / ps("tong"))); them("psCov", pc(ps("hiep_phuong_sai_x2") / ps("tong")))
them("corrLuong", so(LU$corr)); them("hsLuong", so(LU$he_so))
## thành phần ngắn hạn và quy mô
them("nhHHI", so(NH[bien == "hhi", he_so])); them("nhHHIse", so(NH[bien == "hhi", se])); them("nhSoDN", so(NH[bien == "lso_DN", he_so])); them("nhSoDNse", so(NH[bien == "lso_DN", se])); them("nhR", so(NH$r2[1]))
x <- c("\\begin{tabular}{lrr}", "\\toprule", "Biến & Hệ số & Sai số chuẩn\\\\", "\\midrule",
       sprintf("Chỉ số Herfindahl của VA chế biến & %s & %s\\\\", so(NH[bien == "hhi", he_so]), so(NH[bien == "hhi", se])),
       sprintf("Log số doanh nghiệp & %s & %s\\\\", so(NH[bien == "lso_DN", he_so]), so(NH[bien == "lso_DN", se])),
       sprintf("$R^2$ & %s & \\\\", so(NH$r2[1])), sprintf("Số tỉnh & %d & \\\\", as.integer(NH$n[1])), "\\bottomrule", "\\end{tabular}")
ghi(x, "bang_ngan_han.tex")
## mô tả biến tỉnh
nt <- c(r = "Năng suất bền, tổng", trong = "Năng suất bền, trong ngành", cocau = "Năng suất bền, cơ cấu ngành", fdi14 = nb[["fdi14"]], nn14 = nb[["nn14"]], urban10 = nb[["urban10"]],
        lL14 = nb[["lL14"]], kc = "Khoảng cách tới Hà Nội hoặc TP HCM (km)", dien_tu = nb[["dien_tu"]], det_may_da = nb[["det_may_da"]], thuc_pham = nb[["thuc_pham"]], rx_tb = "Phần dư xuất khẩu, 2021--2024")
x <- c("\\begin{tabular}{lrrr}", "\\toprule", "Biến & Trung bình & Độ lệch chuẩn & Số tỉnh\\\\", "\\midrule")
TK <- TK[as.character(variable) != "rx_tb"]
for (i in seq_len(nrow(TK))) x <- c(x, sprintf("%s & %s & %s & %d\\\\", nt[as.character(TK$variable[i])], so(TK$tb[i]), so(TK$dlc[i]), TK$n[i]))
ghi(c(x, "\\bottomrule", "\\end{tabular}"), "bang_mo_ta.tex")

## ---- Hình ----
R0 <- ma_tran(P0); yrs0 <- as.integer(colnames(R0)); C0 <- C_mau(R0); e0 <- khop(C0, yrs0)
H <- abs(outer(yrs0, yrs0, "-")); gh <- sapply(0:HMAX, function(h) mean(C0[H == h])); Hm <- H
lpv <- ifelse(yrs0 >= NAM_CHIA, e0[["lp"]], 1); lav <- ifelse(yrs0 >= NAM_CHIA, e0[["la"]], 1); lev <- ifelse(yrs0 >= NAM_CHIA, e0[["le"]], 1)
Cm <- outer(lpv, lpv) * e0[["sp"]] * e0[["phi_ben"]]^Hm + outer(lav, lav) * e0[["sa"]] * e0[["phi_ngan"]]^Hm + diag(lev^2 * e0[["se"]])
mh_h <- sapply(0:HMAX, function(h) mean(Cm[H == h])); ben_h <- sapply(0:HMAX, function(h) mean((outer(lpv, lpv) * e0[["sp"]] * e0[["phi_ben"]]^Hm)[H == h]))
quartz(file = file.path(BT, "hinh_tu_hpp.pdf"), type = "pdf", width = 6.5, height = 4); par(mar = c(4.2, 4.3, 1, 1), mgp = c(2.4, 0.7, 0))
plot(0:HMAX, gh, pch = 19, col = "#1f4e79", ylim = c(0, max(gh) * 1.1), xlab = "Khoảng cách giữa hai năm (năm)", ylab = "Hiệp phương sai giữa các tỉnh")
lines(0:HMAX, mh_h, col = "#c0504d", lwd = 2); lines(0:HMAX, ben_h, lty = 2, col = "grey40")
legend("bottomleft", c("Số liệu", "Mô hình", "Thành phần bền"), col = c("#1f4e79", "#c0504d", "grey40"), pch = c(19, NA, NA), lty = c(NA, 1, 2), bty = "n", cex = 0.85); dev.off()
V <- rbind(c(v("trong_vung_ben_1"), v("giua_ben_1"), v("trong_vung_ngan_1"), v("giua_ngan_1")), c(v("trong_vung_ben_2"), v("giua_ben_2"), v("trong_vung_ngan_2"), v("giua_ngan_2")))
V <- t(pmax(V, 0)); colnames(V) <- c("2015–2019", "2020–2024")
quartz(file = file.path(BT, "hinh_thanh_phan.pdf"), type = "pdf", width = 6.5, height = 4.2); par(mar = c(3, 4.5, 1, 11), mgp = c(2.6, 0.7, 0), xpd = TRUE)
mau <- c("#1f4e79", "#9dc3e6", "#c0504d", "#f4b183"); barplot(V, col = mau, border = NA, width = 0.6, ylab = "Phương sai chênh lệch năng suất giữa các tỉnh", space = 0.6)
legend("topright", inset = c(-0.62, 0), legend = c("Bền, trong vùng", "Bền, giữa các vùng", "Ngắn hạn, trong vùng", "Ngắn hạn, giữa các vùng"), fill = mau, bty = "n", cex = 0.8, border = NA); dev.off()
quartz(file = file.path(BT, "hinh_mo_men_kg.pdf"), type = "pdf", width = 6.5, height = 4); par(mar = c(4.2, 4.3, 1, 1), mgp = c(2.4, 0.7, 0))
plot(MM$h, MM$M_W, pch = 19, col = "#1f4e79", ylim = c(0, max(c(MM$M_W, MM$f_W)) * 1.2), xlab = "Khoảng cách giữa hai năm (năm)", ylab = "Hiệp phương sai với láng giềng")
lines(MM$h, MM$f_W, col = "#c0504d", lwd = 2); legend("bottomright", c("Số liệu", "Mô hình"), col = c("#1f4e79", "#c0504d"), pch = c(19, NA), lty = c(NA, 1), bty = "n", cex = 0.85); dev.off()
sf_use_s2(FALSE)
hy <- st_read(path.expand("~/NCKH/CNN-SDM_17.11.2026/du_lieu_o_nhiem/ghep_huyen/huyen_G3_638.gpkg"), quiet = TRUE)
tinh <- st_as_sf(aggregate(st_make_valid(hy["province"]), by = list(ten = hy$province), FUN = function(x) x[1]))
khf <- function(s) { s <- gsub("[^a-z]", "", tolower(stringi::stri_trans_general(s, "Latin-ASCII"))); s <- sub("^(tp|thanhpho|tinh)", "", s)
  fcase(s == "daclac", "daklak", s == "daknong", "dacnong", s == "baccan", "backan", s == "hue", "thuathienhue", rep(TRUE, length(s)), s) }
ve <- unique(d0[, .(tinh, ten_tinh)])[, khoa := khf(ten_tinh)]; tinh$khoa <- khf(tinh$ten)
tinh <- merge(tinh, ve[, .(khoa, tinh)], by = "khoa", all.x = TRUE); tinh <- merge(tinh, X[, .(tinh, r)], by = "tinh", all.x = TRUE)
br <- c(-Inf, -0.5, -0.2, 0.2, 0.5, Inf); mau <- c("#b2182b", "#ef8a62", "#f7f7f7", "#67a9cf", "#2166ac")
quartz(file = file.path(BT, "hinh_ban_do.pdf"), type = "pdf", width = 4.2, height = 7); par(mar = c(0, 0, 0, 0))
plot(st_geometry(tinh), col = ifelse(is.na(tinh$r), "grey80", mau[cut(tinh$r, br, labels = FALSE)]), border = "grey40", lwd = 0.3)
legend("bottomleft", c("< −0,5", "−0,5 đến −0,2", "−0,2 đến 0,2", "0,2 đến 0,5", "> 0,5", "không có trong mẫu"), fill = c(mau, "grey80"), bty = "n", cex = 0.7, title = "Năng suất bền (log)"); dev.off()

## ---- sở hữu và quy mô kinh tế (R/45) ----
SQ <- rd("pb_so_huu_quy_mo.csv"); q <- function(c, col = "uoc") SQ[chi_so == c][[col]]
x <- c("\\begin{tabular}{lrl}", "\\toprule", "Đại lượng & Ước lượng & Khoảng 95\\%\\\\", "\\midrule",
       "\\multicolumn{3}{l}{\\textit{Tỷ phần trong phương sai của khác biệt bền về năng suất tổng}}\\\\",
       sprintf("\\quad Phần trong ngành & %s & \\\\", so(PS[thanh_phan == "trong", v] / PS[thanh_phan == "tong", v])),
       sprintf("\\quad Phần cơ cấu ngành & %s & \\\\", so(PS[thanh_phan == "cocau", v] / PS[thanh_phan == "tong", v])),
       sprintf("\\quad Hai lần hiệp phương sai giữa hai phần & %s & \\\\", so(PS[thanh_phan == "hiep_phuong_sai_x2", v] / PS[thanh_phan == "tong", v])),
       "\\multicolumn{3}{l}{\\textit{Tỷ phần trong phương sai của khác biệt bền về năng suất trong ngành}}\\\\",
       sprintf("\\quad Lợi thế của DN có vốn nước ngoài trong tỉnh & %s & %s\\\\", so(q("sh_NN")), kc(q("sh_NN", "lo"), q("sh_NN", "hi"))),
       sprintf("\\quad Lợi thế của DN trong nước trong tỉnh & %s & %s\\\\", so(q("sh_TN")), kc(q("sh_TN", "lo"), q("sh_TN", "hi"))),
       sprintf("\\quad Thành phần sở hữu (tỷ trọng DN có vốn nước ngoài) & %s & %s\\\\", so(q("sh_tp")), kc(q("sh_tp", "lo"), q("sh_tp", "hi"))),
       sprintf("\\quad Phần dư gộp & %s & %s\\\\", so(q("sh_du")), kc(q("sh_du", "lo"), q("sh_du", "hi"))),
       sprintf("\\multicolumn{3}{l}{\\textit{Hệ số tương quan giữa các tỉnh (%d tỉnh có cả hai khu vực ít nhất 8 năm)}}\\\\", as.integer(q("n_hai"))),
       sprintf("\\quad Lợi thế DN nước ngoài và lợi thế DN trong nước & %s & %s\\\\", so(q("cor_NN_TN")), kc(q("cor_NN_TN", "lo"), q("cor_NN_TN", "hi"))),
       sprintf("\\quad Lợi thế DN trong nước và năng suất bền của tỉnh & %s & %s\\\\", so(q("cor_TN_r")), kc(q("cor_TN_r", "lo"), q("cor_TN_r", "hi"))),
       sprintf("\\quad Lợi thế DN nước ngoài và năng suất bền của tỉnh & %s & %s\\\\", so(q("cor_NN_r")), kc(q("cor_NN_r", "lo"), q("cor_NN_r", "hi"))),
"\\bottomrule", "\\end{tabular}")
ghi(x, "bang_so_huu.tex")
x <- c("\\begin{tabular}{lrl}", "\\toprule", "Đại lượng & Ước lượng & Khoảng 95\\%\\\\", "\\midrule",
       "\\multicolumn{3}{l}{\\textit{Nhóm một phần tư tỉnh thấp nhất đạt năng suất bền trung vị (VA trung bình 2020--2024)}}\\\\",
       sprintf("\\quad Tỷ trọng của nhóm trong VA chế biến cả nước & %s & \\\\", so(q("ty_VA_nhom"), 3)),
       sprintf("\\quad Mức tăng VA của nhóm (năng suất tổng) & %s & %s\\\\", so(q("tang_nhom")), kc(q("tang_nhom", "lo"), q("tang_nhom", "hi"))),
       sprintf("\\quad Mức tăng VA chế biến cả nước (năng suất tổng) & %s & %s\\\\", so(q("tang_tong"), 3), kc(q("tang_tong", "lo"), q("tang_tong", "hi"), 3)),
       sprintf("\\quad Tỷ trọng trong VA cả nước của nhóm theo năng suất trong ngành & %s & \\\\", so(q("ty_VA_nhom_trong"), 3)),
       sprintf("\\quad Mức tăng VA của nhóm (riêng năng suất trong ngành) & %s & %s\\\\", so(q("tang_nhom_trong")), kc(q("tang_nhom_trong", "lo"), q("tang_nhom_trong", "hi"))),
       sprintf("\\quad Mức tăng VA chế biến cả nước (riêng năng suất trong ngành) & %s & %s\\\\", so(q("tang_trong"), 3), kc(q("tang_trong", "lo"), q("tang_trong", "hi"), 3)),
       "\\bottomrule", "\\end{tabular}")
ghi(x, "bang_quy_mo.tex")
them("shNN", pc(q("sh_NN"))); them("shTN", pc(q("sh_TN"))); them("shTP", pc(q("sh_tp"))); them("corNNTN", so(q("cor_NN_TN"))); them("corNNTNKC", kc(q("cor_NN_TN", "lo"), q("cor_NN_TN", "hi")))
them("tyVAnhom", so(100 * q("ty_VA_nhom"), 1)); them("tangNhom", pc(q("tang_nhom"))); them("tangTong", so(100 * q("tang_tong"), 1)); them("tangTongKC", kc(100 * q("tang_tong", "lo"), 100 * q("tang_tong", "hi"), 1))
them("tangNhomTrong", pc(q("tang_nhom_trong"))); them("tyVAnhomTrong", so(100 * q("ty_VA_nhom_trong"), 1)); them("tangTrong", so(100 * q("tang_trong"), 1))

## ---- theo phản biện RDE (R/50, R/42, R/30) ----
HT <- rd("rde_hoi_tu.csv"); ht <- function(c) HT[chi_so == c, uoc]
DBR <- rd("rde_do_ben.csv"); MAU <- rd("rde_mau.csv"); DOC <- rd("rde_doc_tfpr.csv"); R2 <- rd("rde_r2.csv"); HB <- rd("rde_blup_he_so.csv"); BL <- rd("rde_blup.csv")
TV <- rd("rde_vung.csv"); MG <- rd("kg_moran_giam.csv"); BOF <- rd("rde_bo_fdi_lon.csv"); SDN <- rd("rde_so_dn.csv")
p98 <- NV[abs(phi_p - 0.98) < 1e-9, p]
x <- c("\\begin{tabular}{lrl}", "\\toprule", "Đại lượng & Ước lượng & Khoảng 95\\% hoặc giá trị $p$\\\\", "\\midrule",
       "\\multicolumn{3}{l}{\\textit{(a) $\\sigma$-hội tụ: phương sai thành phần bền có giảm không}}\\\\",
       sprintf("\\quad Tỷ số phương sai thành phần bền, 2020--24 / 2015--19 & %s & %s\\\\", so(g(co, "ty_vben")), kc(g(co, "ty_vben", "lo"), g(co, "ty_vben", "hi"))),
       sprintf("\\quad Kiểm định tỷ số bằng 1 & & $p$ = %s\\\\", so(ht("p_lambda1"))),
       "\\multicolumn{3}{l}{\\textit{(b) Tính bền vị trí: thành phần bền của từng tỉnh có suy giảm không}}\\\\",
       sprintf("\\quad Phần thành phần bền còn lại sau 10 năm, tập không bị bác bỏ & & [%s; 1,00]\\\\", so(min(nv_tap$giu_10))),
       sprintf("\\quad Kiểm định hội tụ 2\\%% mỗi năm ($\\phi_p=0{,}98$, còn 0,82 sau 10 năm) & & $p$ = %s\\\\", so(p98)),
       "\\multicolumn{3}{l}{\\textit{(c) Hồi quy hội tụ thông thường, 2015--2016 đến 2023--2024}}\\\\",
       sprintf("\\quad Hệ số ước lượng (bình phương nhỏ nhất) & %s & %s\\\\", so(b("beta_ols")), kc(b("beta_ols", "lo"), b("beta_ols", "hi"))),
       sprintf("\\quad Hệ số mô hình ngụ ý: không hội tụ ($\\phi_p=1$) & %s & \\\\", so(ht("b_ngu_y_1"))),
       sprintf("\\quad Hệ số mô hình ngụ ý: hội tụ 2\\%% mỗi năm ($\\phi_p=0{,}98$) & %s & \\\\", so(ht("b_ngu_y_0.98"))),
       sprintf("\\quad Hệ số mô hình ngụ ý: hội tụ 5\\%% mỗi năm ($\\phi_p=0{,}95$) & %s & \\\\", so(ht("b_ngu_y_0.95"))),
       "\\bottomrule", "\\end{tabular}")
ghi(x, "bang_hoi_tu.tex")
them("pLamMot", so(ht("p_lambda1"))); them("pHaiPT", so(p98)); them("nyKhong", so(ht("b_ngu_y_1"))); them("nyHai", so(ht("b_ngu_y_0.98"))); them("nyNam", so(ht("b_ngu_y_0.95")))
them("tocDoLo", so(100 * (1 - min(nv_tap$phi_p)), 0))
## vùng: tỷ phần, mốc ngẫu nhiên
tv <- function(c, col = "uoc") TV[chi_so == c][[col]]
x <- c("\\begin{tabular}{lrrrr}", "\\toprule", " & \\multicolumn{2}{c}{Thành phần bền} & \\multicolumn{2}{c}{Thành phần ngắn hạn}\\\\",
       "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5} Phần & 2015--2019 & 2020--2024 & 2015--2019 & 2020--2024\\\\", "\\midrule")
for (p in c("giua", "trong_vung")) x <- c(x, sprintf("%s & %s & %s & %s & %s\\\\", if (p == "giua") "Giữa sáu vùng" else "Giữa các tỉnh trong cùng vùng",
                                                   so(v(paste0(p, "_ben_1")), 3), so(v(paste0(p, "_ben_2")), 3), so(v(paste0(p, "_ngan_1")), 3), so(v(paste0(p, "_ngan_2")), 3)))
x <- c(x, "\\midrule", sprintf("Tỷ phần giữa vùng trong phương sai bền & %s & %s & & \\\\", so(tv("ty1")), so(tv("ty2"))),
       sprintf("\\quad khoảng 95\\%% (bootstrap phân tầng theo vùng) & %s & %s & & \\\\", kc(tv("ty1", "lo"), tv("ty1", "hi")), kc(tv("ty2", "lo"), tv("ty2", "hi"))),
       sprintf("\\quad gán vùng ngẫu nhiên: trung bình; phân vị 95\\%% & %s; %s & %s; %s & & \\\\", so(tv("ty1", "tb_ngau_nhien")), so(tv("ty1", "p95_ngau_nhien")), so(tv("ty2", "tb_ngau_nhien")), so(tv("ty2", "p95_ngau_nhien"))),
       sprintf("\\quad giá trị $p$ hoán vị nhãn vùng & %s & %s & & \\\\", so(tv("ty1", "p_hoan_vi"), 3), so(tv("ty2", "p_hoan_vi"), 3)),
       sprintf("Thay đổi tỷ phần giữa vùng (2020--24 trừ 2015--19) & \\multicolumn{2}{c}{%s %s; $p$ = %s} & & \\\\", so(tv("chenh")), kc(tv("chenh", "lo"), tv("chenh", "hi")), so(tv("chenh", "p_hoan_vi"), 3)),
       "\\bottomrule", "\\end{tabular}")
ghi(x, "bang_vung.tex")
them("tyBenGiuaVung", pc(tv("ty1"))); them("tyBenGiuaVungHai", pc(tv("ty2"))); them("vgNgauNhien", pc(tv("ty1", "tb_ngau_nhien"))); them("vgPcl", pc(tv("ty1", "p95_ngau_nhien"))); them("vgPmot", so(tv("ty1", "p_hoan_vi"), 2))
them("vgPhai", so(tv("ty2", "p_hoan_vi"), 3)); them("vgPchenh", so(tv("chenh", "p_hoan_vi"), 3)); them("vgChenhKC", kc(tv("chenh", "lo"), tv("chenh", "hi")))
## độ bền theo phản biện
dr <- function(d, c, col = "uoc") DBR[dac_ta == d & chi_so == c][[col]]
ten <- c("Cơ sở" = "Cơ sở", "Chặn s_j ở 0,75" = "Chặn $s_j$ ở 0,75", "Chặn s_j ở 0,80" = "Chặn $s_j$ ở 0,80", "Chặn s_j ở 0,90" = "Chặn $s_j$ ở 0,90", "Không chặn s_j" = "Không chặn $s_j$",
         "Đổi chế độ từ 2019" = "Hệ số tải đổi từ 2019", "Đổi chế độ từ 2021" = "Hệ số tải đổi từ 2021", "Trọng số đường chéo" = "Trọng số đường chéo nghịch đảo phương sai",
         "Bảng không cân bằng (thêm 3 tỉnh)" = "Bảng không cân bằng (63 tỉnh)", "Bỏ 1% DN FDI lớn nhất" = "Bỏ 1\\% DN có vốn nước ngoài lớn nhất mỗi năm",
         "Áp đặt phi_p = 1" = "Áp đặt $\\phi_p=1$", "lambda_a tự do" = "Để $\\lambda^a$ tự do", "56 tỉnh của thước đo OLS" = "56 tỉnh của thước đo so sánh")
x <- c("\\begin{tabular}{lrrrlrl}", "\\toprule", " & & & \\multicolumn{2}{c}{Bền 2020--24} & \\multicolumn{2}{c}{Tỷ số phương sai bền}\\\\", "\\cmidrule(lr){4-5}\\cmidrule(lr){6-7} Đặc tả & Số tỉnh & Bền 2015--19 & ước lượng & khoảng 95\\% & ước lượng & khoảng 95\\%\\\\", "\\midrule")
for (d in names(ten)) x <- c(x, sprintf("%s & %d & %s & %s & %s & %s & %s\\\\", ten[d], as.integer(dr(d, "n_tinh")), so(dr(d, "ty_ben_1")), so(dr(d, "ty_ben_2")),
                                        kc(dr(d, "ty_ben_2", "lo"), dr(d, "ty_ben_2", "hi")), so(dr(d, "ty_vben")), kc(dr(d, "ty_vben", "lo"), dr(d, "ty_vben", "hi"))))
ghi(c(x, "\\bottomrule", "\\end{tabular}"), "bang_rde_do_ben.tex")
khac <- setdiff(names(ten), c("Cơ sở", "lambda_a tự do"))
them("laTuDoBen", pc(dr("lambda_a tự do", "ty_ben_2"))); them("laTuDoBenMot", pc(dr("lambda_a tự do", "ty_ben_1"))); them("laTuDoV", so(dr("lambda_a tự do", "ty_vben")))
them("rdeBenMin", pc(min(sapply(khac, dr, "ty_ben_2")))); them("rdeBenMax", pc(max(sapply(khac, dr, "ty_ben_2"))))
them("phiMotBen", pc(dr("Áp đặt phi_p = 1", "ty_ben_2"))); them("phiMotBenKC", sprintf("[%d; %d]", pc(dr("Áp đặt phi_p = 1", "ty_ben_2", "lo")), pc(dr("Áp đặt phi_p = 1", "ty_ben_2", "hi"))))
them("phiMotV", so(dr("Áp đặt phi_p = 1", "ty_vben"))); them("phiMotVKC", kc(dr("Áp đặt phi_p = 1", "ty_vben", "lo"), dr("Áp đặt phi_p = 1", "ty_vben", "hi")))
them("phiMotVngan", so(dr("Áp đặt phi_p = 1", "ty_vngan")))
them("boFDIBen", pc(dr("Bỏ 1% DN FDI lớn nhất", "ty_ben_2"))); them("boFDIBenMot", pc(dr("Bỏ 1% DN FDI lớn nhất", "ty_ben_1"))); them("boFDIV", so(dr("Bỏ 1% DN FDI lớn nhất", "ty_vben")))
them("boFDIVA", pc(mean(BOF$ty_VA_bo))); them("boFDIsoMin", min(BOF$so_bo)); them("boFDIsoMax", max(BOF$so_bo))
them("tyBenOLSmauMot", so(dr("56 tỉnh của thước đo OLS", "ty_ben_1"))); them("tyBenOLSmauHai", so(dr("56 tỉnh của thước đo OLS", "ty_ben_2")))
## mẫu
mu <- function(c) MAU[chi_so == c, uoc]
them("soO", format(mu("so_o"), big.mark = ".")); them("soOLoai", mu("so_o_loai")); them("tyVAoLoai", so(100 * mu("ty_VA_loai"), 1)); them("tyLoLoai", so(100 * mu("ty_L_loai"), 1))
them("tyVAtinhNgoai", so(100 * mu("ty_VA_tinh_ngoai"), 1))
them("soDNdau", format(round(SDN[nam == 2015, so_DN] / 1000), big.mark = ".")); them("soDNcuoi", format(round(SDN[nam == 2024, so_DN] / 1000), big.mark = "."))
## cách đọc năng suất doanh thu
dc <- function(c, col = "corr") DOC[cap == c][[col]]
tn_doc <- c(trong_pi = "Năng suất trong ngành và tỷ trọng thặng dư trong VA (trong ngành)", trong_lw = "Năng suất trong ngành và log tiền lương bình quân (trong ngành)",
            r_lnl = "Năng suất và log VA phi lao động trên vốn (trong ngành)", lw_lnl = "Log tiền lương và log VA phi lao động trên vốn (trong ngành)",
            r_dL = "Năng suất và tăng lao động, 2015--16 đến 2023--24", r_dK = "Năng suất và tăng vốn, 2015--16 đến 2023--24")
x <- c("\\begin{tabular}{lrl}", "\\toprule", "Cặp biến (khác biệt bền giữa các tỉnh) & Hệ số tương quan & Khoảng 95\\%\\\\", "\\midrule")
for (c in names(tn_doc)) x <- c(x, sprintf("%s & %s & %s\\\\", tn_doc[c], so(dc(c)), kc(dc(c, "lo"), dc(c, "hi"))))
ghi(c(x, "\\bottomrule", "\\end{tabular}"), "bang_doc_tfpr.tex")
them("corPi", so(dc("trong_pi"))); them("corLw", so(dc("trong_lw"))); them("corLnl", so(dc("r_lnl"))); them("corLwLnl", so(dc("lw_lnl"))); them("corLwLnlKC", kc(dc("lw_lnl", "lo"), dc("lw_lnl", "hi")))
them("corDL", so(dc("r_dL"))); them("corDLKC", kc(dc("r_dL", "lo"), dc("r_dL", "hi"))); them("corDK", so(dc("r_dK"))); them("corDKKC", kc(dc("r_dK", "lo"), dc("r_dK", "hi")))
## R2 hiệu chỉnh, ngoài mẫu, BLUP
r2 <- function(m, y, c) R2[mo_hinh == m & bien_pt == y][[c]]
them("rHaiHC", so(r2("(3)", "r", "r2_hc"))); them("rHaiLoo", so(r2("(3)", "r", "r2_loo"))); them("rHaiBlup", so(r2("(3)", "blup", "r2"))); them("tinCay", so(BL[chi_so == "tin_cay_tb10", uoc]))
them("corBlup", so(BL[chi_so == "cor_blup_tb10", uoc]))
## Moran: mức giảm
them("moranGiam", so(MG$giam)); them("pMoranGiam", so(MG$p))

## ---- số chung ----
them("nTinh", KQ[dac_ta == co, so_tinh][1]); them("nTinhOLS", OL$so_tinh[1])
them("vaDau", format(round(mt[nam == 2015, VA]), big.mark = ".")); them("vaCuoi", format(round(mt[nam == 2024, VA]), big.mark = "."))
them("vaLan", so(mt[nam == 2024, VAd] / mt[nam == 2015, VAd], 1)); them("vaLanHH", so(mt[nam == 2024, VA] / mt[nam == 2015, VA], 1)); them("ldDau", so(mt[nam == 2015, L], 1)); them("ldCuoi", so(mt[nam == 2024, L], 1))
q <- quantile(X$r, c(.1, .9)); them("pChinMuoi", so(exp(q[2] - q[1]), 1))
them("tyBaTinh", round(100 * sum(sort(d0[nam == 2024, VA], decreasing = TRUE)[1:3]) / sum(d0[nam == 2024, VA])))
ghi(L, "so_pb.tex"); cat("xong\n")
