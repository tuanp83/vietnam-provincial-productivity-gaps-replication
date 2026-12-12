## 50_tinh_dai.R -- bảng tỉnh dài hạn, ngành chế biến chế tạo, 2013-2024 (VES, tỉnh trụ sở)
## VA, lao động, vốn (TSCĐ ròng; bản ghi có TSCĐ ròng > tổng tài sản coi là thiếu vốn), tỷ trọng lao động có ghi vốn.
source("R/00_cau_hinh.R"); suppressPackageStartupMessages({library(data.table); library(nanoparquet)})
ten <- as.data.table(read_parquet(file.path(DIR_VES, 2021, "va_doanh_nghiep_2021.parquet"), col_select = c("tinh", "ten_tinh")))
ten <- unique(ten[!is.na(ten_tinh) & ten_tinh != "", .(tinh = sprintf("%02d", as.integer(tinh)), ten_tinh)])[!duplicated(tinh)]
d <- rbindlist(lapply(NAM_VES, function(y) {
  v <- as.data.table(read_parquet(file.path(DIR_VES, y, sprintf("va_doanh_nghiep_%d.parquet", y)),
        col_select = c("tinh", "nganh_cap1", "VA", "VA_ss_don_gia2010", "L_cuoi", "NG_ck", "HMLK_ck", "TS_ck", "dung_cho_tong_hop")))
  v <- v[dung_cho_tong_hop == TRUE & nganh_cap1 == "C"][, tinh := sprintf("%02d", as.integer(tinh))][, K := NG_ck - HMLK_ck]
  v[!is.na(K) & !is.na(TS_ck) & K > TS_ck * 1.01, K := NA_real_]
  v[, .(nam = y, VA = sum(VA, na.rm = TRUE), VA10 = sum(VA_ss_don_gia2010, na.rm = TRUE), L = sum(L_cuoi, na.rm = TRUE), K = sum(K, na.rm = TRUE),
        phu_K = sum(L_cuoi[!is.na(K) & K > 0], na.rm = TRUE) / sum(L_cuoi, na.rm = TRUE), so_DN = .N), by = tinh]
}))
d <- merge(d, ten, by = "tinh")
fwrite(d, file.path(DIR_DL, "tinh_chebien_2013_2024.csv"))
if (FALSE) print(d[, .(tinh = .N, VA_duong = sum(VA > 0), K_duong = sum(K > 0), VA_nghin_ty = round(sum(VA) / 1e6), L_trieu = round(sum(L) / 1e6, 2)), by = nam])
quit(save = "no")
x <- d[VA > 0 & K > 0][, `:=`(m1 = log(VA), lK = log(K), lL = log(L))]
x <- x[tinh %in% x[, .N, by = tinh][N == 12, tinh]]
x[, r := resid(lm(m1 ~ factor(nam) + lK + lL + phu_K, x))]
w <- dcast(x, tinh ~ nam, value.var = "r"); R <- as.matrix(w[, -1])
cat("tỉnh cân bằng:", nrow(R), "\n"); print(round(coef(lm(m1 ~ factor(nam) + lK + lL + phu_K, x))[c("lK", "lL")], 3))
ac <- sapply(0:11, function(h) mean(sapply(1:(12 - h), function(t) cov(R[, t], R[, t + h]))))
print(round(rbind(h = 0:11, tu_hiep_phuong_sai = ac, ty_le = ac / ac[1]), 3))
## hội tụ thô: thay đổi 2013/14 -> 2023/24 theo mức đầu kỳ
d0 <- rowMeans(R[, 1:2]); d1 <- rowMeans(R[, 11:12]); print(summary(lm(I(d1 - d0) ~ d0))$coef)
cat("độ lệch chuẩn phần dư theo năm:", round(apply(R, 2, sd), 3), "\n")
