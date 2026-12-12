## 05_so_huu.R -- bảng tỉnh x ngành cấp 2 x năm x khu vực sở hữu (DN có vốn nước ngoài / DN trong nước), 2015-2024
## Xác định DN có vốn nước ngoài:
##  - 2015-2019: mã loại hình 11-13 (bảng mã phiếu 2014-2019); 2020: mã 10-12 (bảng mã phiếu 2020);
##  - 2022-2024: Tyle_Von_NuocNgoai > 0 trong tệp phiếu đầy đủ (ô trống = 0);
##  - 2021: tệp phiếu đầy đủ năm 2021 không chứa phần lớn DN lớn, nên lấy tình trạng của chính DN (theo mã số thuế) năm 2022, nếu không có thì năm 2020.
## Các tổng cộng giống R/04 (VA giảm phát theo P_GO, vốn sổ sách, bỏ TSCĐ ròng > tổng tài sản).
source("R/00_cau_hinh.R"); suppressPackageStartupMessages({library(data.table); library(nanoparquet)})
G <- path.expand("~/Data-NCKH/VES_giai_nen")
doc_dn <- function(y) {
  v <- as.data.table(read_parquet(file.path(DIR_VES, y, sprintf("va_doanh_nghiep_%d.parquet", y)),
        col_select = c("id", "tinh", "vsic2", "nganh_cap1", "loaihinh", "VA", "P_GO", "COMP", "L_cuoi", "NG_ck", "HMLK_ck", "TS_ck", "dung_cho_tong_hop")))
  v <- v[dung_cho_tong_hop == TRUE & nganh_cap1 == "C"][!duplicated(id)]
  v[, `:=`(tinh = sprintf("%02d", as.integer(tinh)), vsic2 = sprintf("%02d", as.integer(vsic2)), K = NG_ck - HMLK_ck, VAd = VA / P_GO * 100)]
  v[!is.na(K) & !is.na(TS_ck) & K > TS_ck * 1.01, K := NA_real_]
  v[, nam := y][]
}
doc_full <- function(y) {
  f <- as.data.table(read_parquet(file.path(G, y, sprintf("full_%d.parquet", y)), col_select = c("Masothue", "Masothue2", "Tyle_Von_NuocNgoai")))
  f[, id := paste0(formatC(Masothue, width = 10, flag = "0"), "-", ifelse(is.na(Masothue2) | Masothue2 == "", "000", Masothue2))]
  f[!duplicated(id), .(id, fdi = !is.na(Tyle_Von_NuocNgoai) & as.numeric(Tyle_Von_NuocNgoai) > 0)]
}
V <- lapply(NAM_DUNG, doc_dn); names(V) <- NAM_DUNG
for (y in NAM_DUNG) { v <- V[[as.character(y)]]
  if (y <= 2019) v[, fdi := as.integer(loaihinh) %in% 11:13]
  else if (y == 2020) v[, fdi := as.integer(loaihinh) %in% 10:12]
  else if (y >= 2022) { f <- doc_full(y); v[, fdi := id %in% f$id[f$fdi]]; v[, phu := id %in% f$id] }
  V[[as.character(y)]] <- v }
## 2021: liên kết theo mã số thuế
s22 <- V[["2022"]][, .(id, fdi22 = fdi)]; s20 <- V[["2020"]][, .(id, fdi20 = fdi)]
v <- merge(merge(V[["2021"]], s22, by = "id", all.x = TRUE), s20, by = "id", all.x = TRUE)
v[, fdi := fifelse(!is.na(fdi22), fdi22, fifelse(!is.na(fdi20), fdi20, FALSE))]; v[, phu := !is.na(fdi22) | !is.na(fdi20)]
cat("2021: phần lao động xác định được sở hữu qua 2022/2020:", round(v[, sum(L_cuoi[phu], na.rm = TRUE) / sum(L_cuoi, na.rm = TRUE)], 3), "\n")
V[["2021"]] <- v[, !c("fdi22", "fdi20")]
for (y in NAM_DUNG) { v <- V[[as.character(y)]]
  cat(y, "tỷ trọng lao động DN có vốn nước ngoài:", round(v[, sum(L_cuoi[fdi], na.rm = TRUE) / sum(L_cuoi, na.rm = TRUE)], 3),
      " VA:", round(v[, sum(VA[fdi], na.rm = TRUE) / sum(VA, na.rm = TRUE)], 3), "\n") }
gom <- function(v) v[, .(VA = sum(VA, na.rm = TRUE), VAd = sum(VAd, na.rm = TRUE), COMP = sum(COMP, na.rm = TRUE), L = sum(L_cuoi, na.rm = TRUE),
                         K = sum(K[!is.na(K) & K > 0]), L_coK = sum(L_cuoi[!is.na(K) & K > 0], na.rm = TRUE), so_DN = .N),
                     by = .(tinh, vsic2, nam, sh = fifelse(fdi, "NN", "TN"))]
fwrite(rbindlist(lapply(V, gom)), file.path(DIR_DL, "tinh_nganh_sh_nam.csv"))
## Kiểm tra độ bền theo phản biện (chuyển giá của DN FDI): bỏ 1% DN có vốn nước ngoài có VA lớn nhất mỗi năm (cả nước)
bo <- rbindlist(lapply(V, function(v) { nn <- v[fdi == TRUE & !is.na(VA)]; nguong <- quantile(nn$VA, 0.99)
  data.table(nam = v$nam[1], so_bo = nn[VA >= nguong, .N], ty_VA_bo = nn[VA >= nguong, sum(VA)] / v[, sum(VA, na.rm = TRUE)],
             ty_L_bo = nn[VA >= nguong, sum(L_cuoi, na.rm = TRUE)] / v[, sum(L_cuoi, na.rm = TRUE)]) }))
fwrite(bo, file.path(DIR_KQ, "rde_bo_fdi_lon.csv")); print(bo)
gom2 <- function(v) { nn <- v[fdi == TRUE & !is.na(VA)]; nguong <- quantile(nn$VA, 0.99); v <- v[!(fdi == TRUE & !is.na(VA) & VA >= nguong)]
  v[, .(VA = sum(VA, na.rm = TRUE), VAd = sum(VAd, na.rm = TRUE), COMP = sum(COMP, na.rm = TRUE), L = sum(L_cuoi, na.rm = TRUE),
        K = sum(K[!is.na(K) & K > 0]), L_coK = sum(L_cuoi[!is.na(K) & K > 0], na.rm = TRUE), so_DN = .N), by = .(tinh, vsic2, nam)] }
fwrite(rbindlist(lapply(V, gom2)), file.path(DIR_DL, "tinh_nganh_nam_bo_fdi_lon.csv"))
