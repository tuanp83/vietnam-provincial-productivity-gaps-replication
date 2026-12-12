## 44_nghich_dao.R -- nghịch đảo kiểm định cho phi_p trên lưới mịn gần 1 (bổ sung cho R/40); ghi thêm vào pb_nghich_dao.csv
txt <- readLines("R/40_chinh.R"); i <- grep("^## ---------------- bootstrap theo tỉnh", txt)
BI0 <- commandArgs(TRUE); commandArgs <- function(...) c("1", "1"); eval(parse(text = txt[1:(i - 1)])); rm(commandArgs)
BI <- if (length(BI0)) as.integer(BI0[1]) else 199L
j1 <- grep("^## ---------------- nghịch đảo kiểm định", txt); j2 <- grep("^LUOI <- ", txt)
P0 <- fread(file.path(DIR_KQ, "pb_thuoc_do.csv"), colClasses = list(character = "tinh"))
eval(parse(text = txt[(j1 + 1):(j2 - 1)]))                                  # R0, C0, e0, hàm sinh
LUOI <- c(0.965, 0.97, 0.975, 0.98, 0.985, 0.99, 0.995)
NV2 <- rbindlist(lapply(LUOI, function(ph) {
  e_r <- khop(C0, yrs0, phi_p = ph); D0 <- e_r[["Q"]] - e0[["Q"]]
  Db <- unlist(mclapply(seq_len(BI), function(b) { set.seed(SEED + 8e4 + round(1000 * ph) * 1000 + b); Rs <- sinh(e_r, ph); Cs <- C_mau(Rs)
    tryCatch(khop(Cs, yrs0, phi_p = ph)[["Q"]] - khop(Cs, yrs0)[["Q"]], error = function(err) NA) }, mc.cores = LOI))
  data.table(phi_p = ph, giu_10 = ph^10, D = D0, p = mean(c(Db, D0) >= D0, na.rm = TRUE)) }))
NV <- rbind(fread(file.path(DIR_KQ, "pb_nghich_dao.csv"))[!phi_p %in% LUOI], NV2)[order(phi_p)]
fwrite(NV, file.path(DIR_KQ, "pb_nghich_dao.csv")); print(NV)
