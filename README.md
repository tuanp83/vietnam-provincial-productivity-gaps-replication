# Replication code: Persistent and transitory manufacturing productivity gaps across Vietnamese provinces, 2015–2024

R code for the paper *Persistent and Transitory Manufacturing Productivity Gaps across Vietnamese Provinces, 2015–2024*.

## Data

The firm-level data of the annual Enterprise Survey (VES) of the General Statistics Office of Vietnam (now the National Statistics Office) are the property of the National Statistics Office and are not included. The author can provide them on request, subject to the National Statistics Office's conditions. The other inputs are provincial urbanisation from the Population and Housing Census (`controls_census.csv`) and district boundaries (a GeoPackage of 638 districts, before the 2025 reorganisation) used to build the province contiguity matrix and the map.

Paths are set in `R/00_cau_hinh.R` (`DIR_DATA`, `DIR_VES`) and at the top of `R/03_W_tinh.R`, `R/05_so_huu.R`, `R/43_bang_hinh_pb.R` and `R/46_bang_hinh_en.R`; adjust them to your copies of the data. Comments in the code are in Vietnamese.

## Running

Run all scripts from the project root, in this order. Intermediate files are written to `du_lieu/` and results to `ket_qua/`.

```
Rscript R/01_tinh_dai.R             # province panel of manufacturing, from VES
Rscript R/02_co_cau_nganh.R         # industry composition of manufacturing employment
Rscript R/03_W_tinh.R               # contiguity matrix, 63 provinces
Rscript R/04_tinh_nganh.R           # province x two-digit industry x year panel; province characteristics
Rscript R/05_so_huu.R               # same panel by ownership; panel without the top 1% foreign-invested firms
Rscript R/10_phan_tich.R 999        # only needed for ket_qua/kc_tinh.csv (distances); other outputs are superseded
Rscript R/40_chinh.R 499 199        # main measure, temporal components model, bootstrap, test inversion, correlates
Rscript R/44_nghich_dao.R 199       # finer test-inversion grid near phi_p = 1
Rscript R/45_so_huu_quy_mo.R 499    # ownership decomposition and accounting exercise
Rscript R/50_phan_bien_RDE.R 499 199  # convergence tests, robustness, sample, TFPR readings, R2 and BLUP
Rscript R/42_vung.R 499 999         # between/within-region decomposition and region-label permutations
Rscript R/30_khong_gian.R           # spatio-temporal model, permutation tests, Moran's I
Rscript R/31_mo_phong_kg.R 500 199  # Monte Carlo for the spatio-temporal model
Rscript R/46_bang_hinh_en.R         # tables, figures and number macros (English)
```

`R/43_bang_hinh_pb.R` produces the same tables in Vietnamese. The number of cores is set by `LOI` in `R/00_cau_hinh.R`; seeds are fixed (`SEED`).

Required R packages: data.table, nanoparquet, sf, spdep, stringi, parallel.

## Licence

MIT.
