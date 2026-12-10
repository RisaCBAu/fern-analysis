dir.create("data_raw", showWarnings = FALSE)
dir.create("results", showWarnings = FALSE)
library(usethis)
usethis::use_git_config(
  user.name  = "RisaCBAu",
  user.email = "hrisako555@gmail.com"
)
usethis::git_sitrep("git", "user")
usethis::use_git()
usethis::create_github_token()
usethis::use_git_ignore(c("data_raw/", "results/"))

library(tidyverse)
library(rgbif)

ferns_gbif <- occ_search(
  scientificName = "Hymenophyllaceae",   # コケシノブ科
  country        = "JP",                  # 日本
  hasCoordinate  = TRUE,                  # 緯度経度がある
  basisOfRecord  = "PRESERVED_SPECIMEN",  # 標本
  year           = "1980,2026",           # 1980年以降
  limit          = 10000
)

ferns_gbif$meta$count    # 件数
ferns_raw <- ferns_gbif$data
dim(ferns_raw)           # 列が 140 もある！

# 必要な列だけ残して、生データとして保存
ferns_raw <- ferns_raw |>
  select(
    key, species, scientificName, taxonRank,
    decimalLatitude, decimalLongitude, coordinateUncertaintyInMeters,
    year, institutionCode, catalogNumber
  )

write_csv(ferns_raw, "data_raw/hymenophyllaceae_gbif.csv")
