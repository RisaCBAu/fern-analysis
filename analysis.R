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

library(tidyverse)
library(rgbif)
library(ape)
library(ftolr)

ferns_raw <- read_csv("data_raw/hymenophyllaceae_gbif.csv")
ferns_raw
ferns_raw |>
  select(species, lat = decimalLatitude, long = decimalLongitude)
ferns_raw |>
  filter(year >= 2020)
ferns_raw |>
  filter(!is.na(coordinateUncertaintyInMeters)) |>
  mutate(uncertainty_km = coordinateUncertaintyInMeters / 1000) |>
  select(coordinateUncertaintyInMeters, uncertainty_km)
ferns_raw |>
  count(taxonRank)
ferns <- ferns_raw |>
  filter(!is.na(species)) |>                          # 種名がある
  mutate(coordinateUncertaintyInMeters =
           replace_na(coordinateUncertaintyInMeters, 0)) |> # 誤差 NA → 0
  filter(coordinateUncertaintyInMeters <= 10000) |>    # 座標の誤差 10km 以下
  select(species, lat = decimalLatitude, long = decimalLongitude) |>
  distinct()                                           # 重複を除く

ferns

grid_size <- 0.2

ferns_grid <- ferns |>
  mutate(
    lat_cell  = floor(lat / grid_size) * grid_size + grid_size / 2,
    long_cell = floor(long / grid_size) * grid_size + grid_size / 2
  ) |>
  distinct(species, lat_cell, long_cell) |>
  mutate(present = 1)  
ferns_grid
pivot_wider(
  names_from  = species,
  values_from = present,
  values_fill = 0
)

richness <- ferns_grid |>
  count(lat_cell, long_cell, name = "richness")

richness |>
  arrange(desc(richness))



library(sf)
japan <- rnaturalearth::ne_countries(
  country = "Japan", scale = "medium", returnclass = "sf"
)

richness_map <- ggplot() +
  geom_sf(data = japan, fill = "grey90", color = "grey60") +
  geom_tile(
    data = richness,
    aes(x = long_cell, y = lat_cell, fill = richness)
  ) +
  scale_fill_viridis_c() +
  labs(x = NULL, y = NULL, fill = "Richness") +
  theme_bw()
ggsave("results/richness_map.png", richness_map, width = 6, height = 6)

# 緯度ごとの平均種数
lat_richness <- richness |>
  group_by(lat_cell) |>
  summarise(mean_richness = mean(richness), n_cells = n(), .groups = "drop")

ggplot(lat_richness, aes(x = lat_cell, y = mean_richness)) +
  geom_line() +
  geom_point() +
  labs(x = "緯度", y = "平均種数")
ggsave("results/richness_by_lat.png", width = 6, height = 6)

# 記録数の多い上位10種
top_species <- ferns_raw |>
  filter(!is.na(species)) |>
  count(species, sort = TRUE, name = "records") |>
  slice_head(n = 10)

top_species |>
  ggplot(aes(x = records, y = reorder(species, records))) +
  geom_col() +
  labs(x = "記録数", y = NULL)
fern_tree <- ft_tree(drop_og = TRUE)
fern_tree
ferns_grid <- ferns_grid |>
  mutate(species_tree = str_replace(species, " ", "_"))

species_list <- ferns_grid |>
  distinct(species_tree) |>
  mutate(in_tree = species_tree %in% fern_tree$tip.label)

species_list |>
  count(in_tree)
species_list |>
  filter(!in_tree)

hymeno_tree <- keep.tip(
  fern_tree,
  species_list |>
    filter(in_tree) |>
    pull(species_tree)
)
plot(hymeno_tree, cex = 0.8)

calc_pd <- function(species, tree) {
  sub_tree <- keep.tip(tree, species)   # 群集の種だけの系統樹
  sum(sub_tree$edge.length)             # 枝の長さの合計
}
calc_pd(c("Hymenophyllum_barbatum", "Crepidomanes_parvulum"), hymeno_tree)
calc_pd(c("Hymenophyllum_barbatum", "Hymenophyllum_polyanthos"), hymeno_tree)


pd_by_cell <- ferns_grid |>
  filter(species_tree %in% hymeno_tree$tip.label) |>
  group_by(lat_cell, long_cell) |>
  filter(n() >= 2) |>                     # 2種以上の地点
  summarize(
    richness = n(),
    pd       = calc_pd(species_tree, hymeno_tree),
    .groups  = "drop"
  )

pd_by_cell

# 種数と PD の関係
ggplot(pd_by_cell, aes(x = richness, y = pd)) +
  geom_point() +
  labs(x = "種数（richness）", y = "系統多様性（PD）")
usethis::use_readme_md()

usethis::use_github()
