packages <- c("magrittr", "tidyverse", "sf", "terra", "fasterize", "foreach")
sapply(packages, library, character.only = T)
sf_use_s2(F)
setwd("~/Downloads/Filovirus")
SNAME <- read.csv("shapefile_bat_names.csv")

ALSH <- read.csv("virus_modelh_27Aug2026shapall.csv")
ALSH %<>%
  mutate(total_shap = apply(.[, 4:72], 1, sum, na.rm = T),
         total_shap_no_filo = apply(.[, 5:72], 1, sum, na.rm = T),
         phylo_shap = apply(.[, 52:69], 1, sum, na.rm = T)) %>%
  left_join(SNAME, by = "species")
PRED <- read.csv("virus_modelh_27Aug2026_predictions.csv") %>%
  left_join(SNAME, by = "species")
POLY <- st_read("~/Downloads/MDD_Mammalia/MDD_Chiroptera.gpkg")
CNTY <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf")
RAST <- rast(CNTY, res = c(1, 1))
POLY %<>% 
  filter(sciname %in% unique(ALSH$new_name))
COUN <- rast(fasterize(sf = POLY, raster::raster(RAST), fun = "count"))

TOTL <- foreach(i = c("EBOV", "BOMV", "BDBV", "TAFV", "RESV", "SUDV", "MARV", "RAVV", "LLOV", "MLAV", "DEHV"), .combine = "c") %do% {
  balt <- POLY %>%
    left_join(ALSH[, c("new_name", "virus", "total_shap_no_filo")] %>% filter(virus == i), by = c("sciname" = "new_name"))
  RAST <- rast(CNTY, res = 1)
  SR <- rast(fasterize(balt, raster::raster(RAST), field = "total_shap_no_filo", by = "total_shap_no_filo"))
  TOTL <- sum(SR * (COUN/1216), na.rm = T)
  names(TOTL) <- i
  TOTL
}

PHYL <- foreach(i = c("EBOV", "BOMV", "BDBV", "TAFV", "RESV", "SUDV", "MARV", "RAVV", "LLOV", "MLAV", "DEHV"), .combine = "c") %do% {
  balt <- POLY %>%
    left_join(ALSH[, c("new_name", "virus", "phylo_shap")] %>% filter(virus == i), by = c("sciname" = "new_name"))
  RAST <- rast(CNTY, res = 1)
  SR <- rast(fasterize(balt, raster::raster(RAST), field = "phylo_shap", by = "phylo_shap"))
  TOTL <- sum(SR * (COUN/1216), na.rm = T)
  names(TOTL) <- i
  TOTL
}

balt <- POLY %>%
  left_join(PRED[, c("new_name", "virus", "pred_value")] %>% filter(virus == "EBOV"), by = c("sciname" = "new_name"))
SR <- rast(fasterize(balt, raster::raster(RAST), field = "pred_value", by = "pred_value"))
#write.csv(as.data.frame(TOTL, xy = T), "shap_geometric_mean_modelh.csv", row.names = T)
ALSH <- read.csv("shap_geometric_mean_modelh.csv")
WATR <- st_read("~/Downloads/Filovirus/waterbodies.shp") %>%
  group_by(Name1) %>%
  summarise()
CNTY <- rnaturalearth::ne_countries(scale = "medium", returnclass = "sf")
CONT <- CNTY %>%
  mutate(continent = case_when(continent %in% c("Europe", "Africa", "Asia", "Oceania") ~ "Eurasia",
                               continent %in% c("North America", "South America") ~ "Americas",
                               T ~ continent)) %>%
  group_by(continent) %>%
  summarise()
COLS <- c(
  "#3B0014", "#67001F", "#A50026", "#D73027", "#F46D43", 
  "#FDAE61", "#FEE090", "#FFFFBF", "#E0F3F8", "#ABD9E9", 
  "#74ADD1", "#4575B4", "#313695", "#08306B", "#021535"
)
COLS <- c(
  "#67001F", "#A50026", "#D73027", "#F46D43", "#FDAE61", 
  "#FEE090", "#FFFFBF", "#E0F3F8", "#ABD9E9", "#74ADD1", 
  "#4575B4", "#08306B", "#021535"
)
ALSH %>%
  mutate(cut_shap = cut(EBOV, c(-100, -50, -30, -10, -5, -2.5, 0, 2.5, 5, 10, 15, 30, 50, 70.3), include.lowest = T)) %>%
  ggplot() +
  geom_sf(data = CNTY,
          fill = "bisque2") +
  geom_tile(aes(x = x,
                y = y,
                fill = cut_shap)) +
  geom_sf(data = CNTY,
          fill = "transparent",
          color = "black",
          linewidth = 0.03) +
  geom_sf(data = CONT,
          fill = "transparent",
          color = "black",
          linewidth = 0.06) +
  geom_sf(data = WATR,
          fill = "white",
          color = "black",
          linewidth = 0.02) +
  scale_fill_manual(name = "Average SHAP value",
                    values = rev(COLS),
                    #palette = "RdYlBu", direction = -1,
                    labels = c("< (50)", "(50) - (30)", "(30) - (10)", "(10) - (5)", "(5) - (2.5)", "(2.5) - 0", "0 - 2.5", "2.5 - 5", "5 - 10", "10 - 15", "15 - 30", "30 - 50", "> 50")) +
  coord_sf(ylim = c(-60, 90),
           expand = F) +
  scale_x_continuous(breaks = seq(-180, 180, 60)) +
  scale_y_continuous(breaks = seq(-60, 90, 30)) +
  theme(panel.background = element_rect(fill = "white",
                                        color = "black"),
        panel.border = element_rect(fill = "transparent",
                                    color = "black",
                                    linewidth = 1),
        panel.grid.major = element_line(color = "grey80")) +
  labs(x = NULL,
       y = NULL) +
  guides(fill = guide_legend(ncol = 2))
ggsave("Figure5MapModelHEBOV.png", units = "in", width = 7.5, height = 3.2)

mean(SR, na.rm = T) %>%
  as.data.frame(xy = T) %>% 
  cbind(as.data.frame(COUN)) %>%
  mutate(cut_diff = cut(mean, c(100, seq(160, 320, 20)), include.lowest = T)) %>%
  filter(!is.na(mean)) %>%
  ggplot() +
  geom_sf(data = CNTY,
          fill = "bisque2") +
  geom_tile(aes(x = x,
                y = y,
                fill = cut_diff)) +
  geom_sf(data = CNTY,
          fill = "transparent",
          color = "black",
          linewidth = 0.03) +
  geom_sf(data = CONT,
          fill = "transparent",
          color = "black",
          linewidth = 0.06) +
  geom_sf(data = WATR,
          fill = "white",
          color = "black",
          linewidth = 0.02) +
  scale_fill_viridis_d(na.value = "transparent", option = "B",
                       labels = c("< 160", "160 - 180", "180 - 200", "200 - 220", "220 - 240", "240 - 260", "260 - 280", "280 - 300", "300 - 320"),
                       name = "Mean EBOV AUC") +
  coord_sf(ylim = c(-60, 90),
           expand = F) +
  gghighlight::gghighlight(layer >= 5, unhighlighted_params = list(alpha = 0.6)) +
  scale_x_continuous(breaks = seq(-180, 180, 60)) +
  scale_y_continuous(breaks = seq(-60, 90, 30)) +
  theme(panel.background = element_rect(fill = "white",
                                        color = "black"),
        panel.border = element_rect(fill = "transparent",
                                    color = "black",
                                    linewidth = 1),
        panel.grid.major = element_line(color = "grey80")) +
  labs(x = NULL,
       y = NULL)
ggsave("Figure5EBOVPredMean.png", units = "in", width = 7.5, height = 3.2)
