## 00_cau_hinh.R -- đường dẫn và hằng số (chạy mọi script từ thư mục gốc của dự án)
options(stringsAsFactors = FALSE, warn = 1)
DIR_DATA <- path.expand("~/Data-NCKH"); DIR_VES <- file.path(DIR_DATA, "VES_ket_qua")
DIR_DL <- "du_lieu"; DIR_KQ <- "ket_qua"; NAM_VES <- 2015:2024;   # giai đoạn phân tích 2015-2024 (người dùng chọn 12/12/2026)
NAM_DUNG <- 2015:2024; NAM_CHIA <- 2020L; SEED <- 20261212L
Sys.setenv(VECLIB_MAXIMUM_THREADS = "1", OMP_NUM_THREADS = "1"); LOI <- 9L   # người dùng cho phép 9 lõi (12/12)
