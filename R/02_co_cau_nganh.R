## 02_co_cau_nganh.R -- cơ cấu lao động trong ngành chế biến theo tỉnh (trung bình 2013-2024), từ VES (mã VSIC cấp 2)
source("R/00_cau_hinh.R"); suppressPackageStartupMessages({library(data.table); library(nanoparquet)})
nhom <- function(v) fcase(v %in% c("26", "27"), "dien_tu", v %in% c("13", "14", "15"), "det_may_da", v %in% c("10", "11", "12"), "thuc_pham", default = "khac")
cc <- rbindlist(lapply(NAM_VES, function(y) {
  v <- as.data.table(read_parquet(file.path(DIR_VES, y, sprintf("va_doanh_nghiep_%d.parquet", y)), col_select = c("tinh", "nganh_cap1", "vsic2", "L_cuoi", "dung_cho_tong_hop")))
  v <- v[dung_cho_tong_hop == TRUE & nganh_cap1 == "C"][, `:=`(tinh = sprintf("%02d", as.integer(tinh)), nh = nhom(sprintf("%02d", as.integer(vsic2))))]
  v[, .(nam = y, L = sum(L_cuoi, na.rm = TRUE)), by = .(tinh, nh)]
}))
cc <- dcast(cc[, .(ty = L / sum(L), nh), by = .(tinh, nam)], tinh + nam ~ nh, value.var = "ty", fill = 0)
fwrite(cc[, lapply(.SD, mean), by = tinh, .SDcols = c("dien_tu", "det_may_da", "thuc_pham", "khac")], file.path(DIR_DL, "tinh_co_cau_nganh.csv"))
print(cc[, lapply(.SD, function(v) round(mean(v), 3)), by = nam, .SDcols = c("dien_tu", "det_may_da", "thuc_pham")])
