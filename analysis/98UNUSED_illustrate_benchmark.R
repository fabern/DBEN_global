# library(tidyverse)
# library(ggplot2)
# #renv::install("geco-bern/rgeco")
# #library(rgeco)


# # df_benchmark <- readr::read_csv(
# #   "~/data/scratch/GitHub/geco-bern/DBEN_global/DBEN_global_simulations_paper/Benchmarking_data/AI4PEX_obs_D3.csv")
# # df_benchmark <- readr::read_csv(
# #   "data-raw/email_2026-04-01_18h05/Benchmarking_data/OLD(AI4PEX_obs_D3).csv")
# df_benchmark <- readr::read_csv(
#   "data-raw/email_2026-04-01_18h05/Benchmarking_data/TreeMort_D1_3_V1.csv")
# df_region_descriptors <- readr::read_csv(
#   "data-raw/email_2026-04-01_18h05/Workshop_21_23April_AI4PEXmeetsDBEN/Ecoregions2017.csv")
# df_ecoregions <- readr::read_table(
#   "data-raw/email_2026-04-01_18h05/Workshop_21_23April_AI4PEXmeetsDBEN/gridlist_ecoregion.txt")


# df_benchmark <- readr::read_csv(
#   "data-raw/email_2026-04-01_18h05/Benchmarking_data/TreeMort_D1_3_V1.csv")
# df_benchmark |> group_by(Lat,Lon, country) |> summarise(n())
# # # A tibble: 3,689 × 4
# # # Groups:   Lat, Lon [3,662]
# #      Lat   Lon country   `n()`
# #    <dbl> <dbl> <chr>     <int>
# #  1 -21.2 149.  Australia     8
# #  2 -18.2 146.  Australia     8
# #  3 -17.8 146.  Australia     9
# #  4 -17.2 -64.8 Bolivia       2
# #  5 -17.2 145.  Australia     9
# #  6 -17.2 146.  Australia    10
# #  7 -16.8 145.  Australia     9
# #  8 -16.8 146.  Australia    10
# #  9 -16.2 -64.8 Bolivia       1
# # 10 -16.2 145.  Australia     9
# # # ℹ 3,679 more rows
# # # ℹ Use `print(n = ...)` to see more rows

# ggplot(df_benchmark, aes(x=year, y=paste0(Lat,Lon))) + geom_point() +
#   theme(axis.text.y = element_blank())

# # rnaturalearth::ne_download("~/data/", scale = "large")
# # rnaturalearth::ne_download("~/data/", scale = "medium")
# base_plot <- plot_map_simpl(dir_ne = "~/data/") 
# base_plot +
#   geom_point(data = df_benchmark, mapping = aes(x=Lon, y=Lat), size = 0.05)

