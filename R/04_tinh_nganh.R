## 04_tinh_nganh.R -- bảng tỉnh x ngành cấp 2 x năm (chế biến, chế tạo, 2013-2024) và đặc điểm tỉnh
## Từ bộ VA doanh nghiệp đã kiểm (~/Data-NCKH/VES_ket_qua), chỉ bản ghi dung_cho_tong_hop.
##  - VA giảm phát theo chỉ số giá sản xuất ngành cấp 2 (P_GO, gốc 2010 = 100) của chính doanh nghiệp.
##  - Vốn: tài sản cố định ròng cuối năm (giá trị sổ sách); bản ghi có TSCĐ ròng > tổng tài sản không cộng vào vốn.
##  - Hai cách xếp địa bàn: tỉnh trụ sở (va_doanh_nghiep) và tỉnh đặt cơ sở (huyen/va_co_so, chia theo tỷ trọng lao động cơ sở).
##  - Đặc điểm tỉnh: số DN, chỉ số tập trung Herfindahl của VA, tỷ trọng lao động DN nhà nước và DN FDI đầu kỳ
##    (mã loại hình phiếu 2014: 01-04 nhà nước nắm > 50% hoặc 100%; 11-13 vốn nước ngoài), tiền lương bình quân.
source("R/00_cau_hinh.R"); suppressPackageStartupMessages({library(data.table); library(nanoparquet)})
doc_dn <- function(y) {
  v <- as.data.table(read_parquet(file.path(DIR_VES, y, sprintf("va_doanh_nghiep_%d.parquet", y)),
        col_select = c("id", "tinh", "vsic2", "nganh_cap1", "loaihinh", "VA", "P_GO", "COMP", "L_cuoi", "NG_ck", "HMLK_ck", "TS_ck", "dung_cho_tong_hop")))
  v <- v[dung_cho_tong_hop == TRUE & nganh_cap1 == "C"][!duplicated(id)]
  v[, `:=`(tinh = sprintf("%02d", as.integer(tinh)), vsic2 = sprintf("%02d", as.integer(vsic2)), K = NG_ck - HMLK_ck, VAd = VA / P_GO * 100)]
  v[!is.na(K) & !is.na(TS_ck) & K > TS_ck * 1.01, K := NA_real_]
  v[, nam := y][]
}
gom <- function(v) v[, .(VA = sum(VA, na.rm = TRUE), VAd = sum(VAd, na.rm = TRUE), COMP = sum(COMP, na.rm = TRUE), L = sum(L_cuoi, na.rm = TRUE),
                         K = sum(K[!is.na(K) & K > 0]), L_coK = sum(L_cuoi[!is.na(K) & K > 0], na.rm = TRUE), so_DN = .N), by = .(tinh, vsic2, nam)]
TS <- list(); CS <- list(); DD <- list()
for (y in NAM_VES) {
  v <- doc_dn(y); TS[[as.character(y)]] <- gom(v)
  ## đặc điểm tỉnh trong năm
  DD[[as.character(y)]] <- v[, .(nam = y, so_DN = .N, hhi = { s <- pmax(VA, 0) / sum(pmax(VA, 0)); sum(s^2) },
                                 nn_L = if (y <= 2019) sum(L_cuoi[as.integer(loaihinh) %in% 1:4], na.rm = TRUE) / sum(L_cuoi, na.rm = TRUE) else NA_real_,
                                 fdi_L = if (y <= 2019) sum(L_cuoi[as.integer(loaihinh) %in% 11:13], na.rm = TRUE) / sum(L_cuoi, na.rm = TRUE) else NA_real_,
                                 luong = sum(COMP, na.rm = TRUE) / sum(L_cuoi, na.rm = TRUE)), by = tinh]
  ## theo nơi đặt cơ sở
  cs <- as.data.table(read_parquet(file.path(DIR_VES, y, "huyen", sprintf("va_co_so_%d.parquet", y)), col_select = c("id", "tinh", "ty_trong", "nganh_cap1", "VA", "COMP", "L_cuoi")))
  cs <- cs[nganh_cap1 == "C"][, tinh := sprintf("%02d", as.integer(tinh))]
  cs <- merge(cs, v[, .(id, vsic2, P_GO, K_dn = K)], by = "id")
  cs[, `:=`(VAd = VA / P_GO * 100, K = K_dn * ty_trong, L_cuoi = L_cuoi)]
  CS[[as.character(y)]] <- cs[, .(VA = sum(VA, na.rm = TRUE), VAd = sum(VAd, na.rm = TRUE), COMP = sum(COMP, na.rm = TRUE), L = sum(L_cuoi, na.rm = TRUE),
                                  K = sum(K[!is.na(K) & K > 0]), L_coK = sum(L_cuoi[!is.na(K) & K > 0], na.rm = TRUE), so_DN = uniqueN(id)), by = .(tinh, vsic2)][, nam := y][]
  cat(y, "DN:", nrow(v), " ngành cấp 2:", uniqueN(v$vsic2), " VA giảm phát/VA:", round(sum(v$VAd, na.rm = TRUE) / sum(v$VA, na.rm = TRUE), 3), "\n")
}
fwrite(rbindlist(TS), file.path(DIR_DL, "tinh_nganh_nam.csv")); fwrite(rbindlist(CS), file.path(DIR_DL, "tinh_nganh_nam_coso.csv"))
fwrite(rbindlist(DD), file.path(DIR_DL, "tinh_dac_diem_nam.csv"))
