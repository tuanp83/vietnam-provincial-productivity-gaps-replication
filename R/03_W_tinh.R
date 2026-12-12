## 03_W_tinh.R -- ma trận kề cận 63 tỉnh (ranh giới trước 2025), gộp từ ranh giới 638 huyện thống nhất
source("R/00_cau_hinh.R"); suppressPackageStartupMessages({library(data.table); library(sf); library(spdep)})
sf_use_s2(FALSE)
hy <- st_read(path.expand("~/NCKH/CNN-SDM_17.11.2026/du_lieu_o_nhiem/ghep_huyen/huyen_G3_638.gpkg"), quiet = TRUE)
tinh <- aggregate(st_make_valid(hy["province"]), by = list(ten = hy$province), FUN = function(x) x[1])
tinh <- st_as_sf(tinh); cat("số tỉnh trên bản đồ:", nrow(tinh), "\n")
kh <- function(s) { s <- gsub("[^a-z]", "", tolower(stringi::stri_trans_general(s, "Latin-ASCII"))); s <- sub("^(tp|thanhpho|tinh)", "", s)
  fcase(s == "daclac", "daklak", s == "daknong", "dacnong", s == "baccan", "backan", s == "hue", "thuathienhue", rep(TRUE, length(s)), s) }
tinh$khoa <- kh(tinh$ten)
ve <- fread(file.path(DIR_DL, "tinh_chebien_2013_2024.csv"), colClasses = list(character = "tinh"))
ve <- unique(ve[, .(tinh, ten_tinh)])[, khoa := kh(ten_tinh)]
cat("không khớp (bản đồ):", setdiff(tinh$khoa, ve$khoa), " (VES):", setdiff(ve$khoa, tinh$khoa), "\n")
tinh <- merge(tinh, ve[, .(khoa, tinh)], by = "khoa")
nb <- poly2nb(tinh, queen = TRUE, snap = 1e-4); cat("láng giềng TB:", mean(card(nb)), " tỉnh không láng giềng:", sum(card(nb) == 0), "\n")
tam <- suppressWarnings(st_coordinates(st_centroid(st_geometry(tinh))))
saveRDS(list(ma = tinh$tinh, nb = nb, tam = tam), file.path(DIR_DL, "W_tinh.rds"))
