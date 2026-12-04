packages <- c("tidyverse", "magrittr", "patchwork", "gghighlight", "ggtext", "foreach", "reshape2")
sapply(packages, library, character.only = T)
setwd("~/Desktop/RevisionAnalysis/")
source("~/Desktop/Filovirus/FiloPlotFunctions.R")
SIMP <- read.csv("virus_modelh_07Oct2026_simp.csv")
SHAP <- read.csv("virus_modelh_07Oct2026_shap.csv")
DICT <- cbind.data.frame(var = c("filo_pco2", "adult_mass_g", "adult_forearm_length_mm", "max_longevity_d", "female_maturity_d", "female_relative_maturity", "gestation_length_d", "litter_size_n", "litters_per_year_n", "interbirth_interval_d", "weaning_age_d", "hibernation_torpor", "home_range_km2", "geographic_range_km2", "dphy_invertebrate", "dphy_plant", "det_nect", "det_diet_breadth_n", "omnivore", "upper_elevation_m", "island_dwelling", "disected_by_mountains", "habitat_breadth_n", "foraging_scansorial", "island_mainland", "island_endemic", "bio_palearctic", "bio_afrotropical", "bio_indomalayan", "iucn_forest", "iucn_savanna", "iucn_shrubland", "iucn_grassland", "iucn_rocky", "iucn_caves", "iucn_artificialterr", "iucn_moistforest", "relative_wing_loading", "aspect_ratio", "migration", "cave_roost", "cavity_roost", "foliage_roost", "generalist_roost", "maximum_frequency_kHz", "total_slope_kHzms", "min_aridity_index", "mean_aridity_index", "tipDR_harmMean", "pco_1", "pco_2", "pco_3", "pco_4", "pco_5", "pco_6", "pco_7", "pco_8", "pco_9", "pco_10", "pco_11", "pco_12",  "pco_13", "pco_14", "pco_15", "pco_16", "pco_17", "type_short_broadband_fundamental", "type_short_broadband_multiharmonic", "type_constant"),
                         type = c("phylogenetic", "size", "size", "reproduction", "reproduction", "reproduction", "reproduction", "reproduction", "reproduction", "reproduction", "reproduction", "movement", "movement", "movement", "diet", "diet", "diet", "diet", "diet", "habitat", "geography", "geography", "habitat", "movement", "geography", "geography", "geography", "geography", "geography", "habitat", "habitat", "habitat", "habitat", "habitat", "habitat", "habitat", "habitat", "size", "size", "movement", "habitat", "habitat", "habitat", "habitat", "echolocation", "echolocation", "geography", "geography", "phylogenetic", "phylogenetic", "phylogenetic", "phylogenetic", "phylogenetic", "phylogenetic", "phylogenetic", "phylogenetic", "phylogenetic", "phylogenetic", "phylogenetic", "phylogenetic", "phylogenetic", "phylogenetic", "phylogenetic", "phylogenetic", "phylogenetic", "phylogenetic", "echolocation", "echolocation", "echolocation"))
COLS <- RColorBrewer::brewer.pal(8, "Dark2")
COLS <- cbind.data.frame(value = rev(COLS[1:8]),
                         name = c("echolocation", "diet", "geography", "habitat", "movement", "phylogenetic", "reproduction", "size"))
VARS <- SIMP %>%
  group_by(variable) %>%
  summarise(n = sum(mean_shap_score >= 1, na.rm = T),
            mean_shap_score = mean(mean_shap_score)) %>%
  arrange(desc(mean_shap_score)) %>%
  data.frame() %$%
  variable[1:17]
SIMP %<>%
  group_by(variable) %>%
  summarise(mean_value = mean(mean_shap_score),
            n = sum(mean_shap_score >= 1),
            min_value = min(mean_shap_score),
            max_value = max(mean_shap_score))
SIMP %<>%
  mutate(variable = gsub("log_", "", variable)) %>%
  left_join(DICT, by = c("variable" = "var"))
SIMP %<>%
  filter(n > 0)
SIMP <- SIMP[SIMP$variable %in% VARS, ]
IMP <- SIMP %>%
  ggplot() +
  geom_point(aes(x = mean_value,
                 y = variable,
                 color = type),
             size = 2, show.legend = T) +
  geom_linerange(aes(xmin = min_value,
                     xmax = max_value,
                     y = variable,
                     color = type),
                 linewidth = 1, show.legend = T) +
  scale_color_manual(name = "Variable Type",
                     limits = COLS$name,
                     values = COLS$value) +
  labs(x = "|SHAP value|", y = "Variable") +
  scale_y_discrete(limits = SIMP$variable[order(SIMP$mean_value, decreasing = F)],
                   labels = SIMP$variable[order(SIMP$mean_value, decreasing = F)]) +
  scale_x_continuous(breaks = seq(0, 25, 5)) +
  theme(panel.background = element_rect(fill = "white",
                                        color = "grey50"),
        panel.grid.major = element_line(color = "grey90"),
        legend.position = "inside",
        legend.position.inside = c(0.81, 0.28),
        legend.text = element_text(size = 6),
        legend.title = element_text(size = 8),
        legend.background = element_rect(color = "grey50",
                                         linewidth = 0.3),
        legend.key = element_rect(fill = "white"),
        axis.text.y = ggtext::element_markdown())
df_std <- SHAP %>%
  mutate(variable = gsub("log_", "", variable)) %>%
  group_by(variable) %>%
  mutate(std_val = if (max(rfvalue, na.rm = TRUE) == min(rfvalue, na.rm = TRUE)) {
      0.5
    } else {
      (rfvalue - min(rfvalue, na.rm = TRUE)) / 
        (max(rfvalue, na.rm = TRUE) - min(rfvalue, na.rm = TRUE))
    }) %>%
  ungroup()
DIR <- df_std %>%
  filter(variable %in% SIMP$variable,
         !is.na(rfvalue)) %>%
  ggplot() +
  ggbeeswarm::geom_quasirandom(aes(x = value,
                                   y = variable,
                                   color = std_val)) +
  geom_vline(aes(xintercept = 0),
             linewidth = 1) +
  scale_color_viridis_c(option = "D",
                        breaks = seq(0, 1, 0.2)) +
  labs(x = "SHAP value",
       y = NULL,
       color = "Standardized\nValue") +
  scale_y_discrete(limits = SIMP$variable[order(SIMP$mean_value, decreasing = F)]) +
  theme(panel.background = element_rect(fill = "white",
                                        color = "grey50"),
        panel.grid.major = element_line(color = "grey90"),
        aspect.ratio = 1.3,
        legend.position = "right",
        legend.key = element_rect(fill = "white"),
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank()) +
  guides(color = guide_colorbar(barheight = 10,
                                ticks = T,
                                ticks.colour = "black",
                                frame.colour = "black",
                                frame.linewidth = 0.5,
                                ticks.linewidth = 0.5))
VRIM <- IMP + DIR
ggsave("ModelH_ImportanceReduced.png", units = "in", width = 12, height = 6)

SIMP <- read.csv("virus_modelh_07Oct2026_simp.csv")
SIMP %<>%
  mutate(variable = gsub("log_", "", variable),
         value = str_extract(variable, "X0|X1|unknown"),
         variable = gsub("_X0|_X1|_unknown", "", variable)) %>%
  group_by(variable, iteration) %>%
  summarise(mean_shap_score = sum(mean_shap_score)) %>%
  left_join(DICT, by = c("variable" = "var")) 
str_extract(SIMP$variable, "X0|X1|unknown")
MNVL <- SIMP %>%
  filter(variable != "filo_pco2",
         variable %in% VARS) %>%
  group_by(variable, type) %>%
  summarise(mean_shap_score = mean(mean_shap_score))
PLT3 <- SIMP %>%
  filter(variable != "filo_pco2",
         variable %in% VARS) %>%
  ggplot() +
  geom_jitter(aes(x = mean_shap_score,
                 y = variable,
                 color = type)) +
  geom_point(data = MNVL,
             aes(x = mean_shap_score,
                 y = variable),
             fill = "black",
             shape = 21,
             alpha = 0.7,
             size = 5) +
  facet_wrap(~factor(variable, levels = rev(MNVL$variable[order(MNVL$mean_shap_score, decreasing = F)])), ncol = 1, scales = "free_y", strip.position = "left") +
  labs(y = "Variable",
       x = "Mean |SHAP| Value") +
  scale_color_manual(name = "Variable Type",
                     limits = COLS$name[c(-2, -7)],
                     values = COLS$value[c(-2, -7)]) +
  theme(panel.background = element_rect(fill = "white",
                                        color = "grey50"),
        panel.grid.major = element_line(color = "grey90"),
        legend.position = "bottom",
        legend.key = element_rect(fill = "white"),
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank(),
        strip.text.y.left = element_text(angle = 0),
        strip.background = element_rect(fill = "seashell",
                                        color = "black"))
FILO <- read.csv("~/Desktop/Filovirus/FilovirusFamilyPCoA.csv")
PLT1 <- FILO[1:11, ] %>%
  ggplot(aes(x = filo_pco2,
             y = virus)) +
  geom_point(color = "#7570B3",
             size = 3) +
  labs(x = "Filovirus PCo 2",
       y = NULL) +
  scale_x_continuous(expand = expansion(mult = c(0.1, 0.1))) +
  scale_y_discrete(limits = arrange(FILO[1:11, ], filo_pco2)$virus, position = "right",
                   expand = expansion(add = c(0.55, 1))) +
  #expand = expansion(add = c(0.52, 1.82))) +
  theme(panel.background = element_rect(fill = "white",
                                        color = "grey50"),
        panel.grid.major = element_line(color = "grey85"),
        margins = margin(0, 0, 0, 0, "pt"),
        panel.border = element_rect(fill = "transparent",
                                    color = "black"),
        axis.text.y = element_blank())

PLT2 <- SHAP %>%
  filter(variable == "filo_pco2") %>%
  ggplot() +
  geom_density_ridges2(aes(y = virus,
                           x = value),
                       fill = "#7570B3", 
                       jittered_points = T,
                       point_size = 0.05,
                       point_color = "#7570B3",
                       point_alpha = 0.1,
                       scale = 1,
                       rel_min_height = 0.001,
                       position = "raincloud") +
  geom_vline(xintercept = 0) +
  labs(x = "SHAP Values",
       y = NULL) +
  scale_y_discrete(limits = arrange(FILO[1:11, ], filo_pco2)$virus) +
  scale_x_continuous(expand = c(0, 0),
                     breaks = seq(-125, 125, 25)) +
  theme(panel.background = element_rect(fill = "white",
                                        color = "grey50"),
        margins = margin(0, 0, 0, 0, "pt"),
        panel.grid.major = element_line(color = "grey85"),
        panel.border = element_rect(fill = "transparent",
                                    color = "black"))
PLTS <- PLT1 + PLT2 + plot_layout(widths = c(0.25, 1), axes = "collect")
cowplot::plot_grid(PLTS, PLT3, ncol = 1, rel_heights = c(0.4, 1), labels = c("A", "B"), label_size = 21, label_x = -0.07) + PLT4 + plot_layout(widths = c(0.6, 1)) + plot_annotation(tag_levels = list(c("", "C"))) & theme(plot.margin = margin(8, 8, 8, 8, "pt"), plot.tag = element_text(size = 21))
ggsave("ImportancePlotR.svg", units = "in", width = 13.5, height = 9)

VIP <- read.csv("~/Desktop/Models/virus_modelh_27Aug2026_perm_imp.csv")
VIP %<>%
  mutate(Variable = gsub("log_", "", Variable)) %>%
  filter(!Variable %in% c("bat_id", "species", "family", "virus", "filo_pco2")) %>%
  left_join(DICT, by = c("Variable" = "var")) 
VIP %>%
  ggplot() +
  geom_bar(aes(x = Importance,
               y = Variable,
               fill = type),
           stat = "identity") +
  geom_errorbar(aes(xmax = Importance + StDev,
                    xmin = Importance - StDev,
                    y = Variable)) +
  scale_y_discrete(limits = VIP$Variable[order(VIP$Importance, decreasing = F)]) +
  scale_x_continuous(breaks = seq(-1, 2.5, 0.5)) +
  scale_fill_manual(name = "Variable Type",
                     limits = COLS$name,
                     values = COLS$value) +
  labs(x = "Permutation Importance") +
  theme(aspect.ratio = 1.8,
        panel.background = element_rect(fill = "white",
                                        color = "grey50"),
        panel.grid.major = element_line(color = "grey90"),
        legend.position = "right",
        legend.key = element_rect(fill = "white"))
ggsave("PermImportance.png", units = "in", width = 9, height = 9)
