library(foreach)
library(gghighlight)
library(patchwork)
library(tidyverse)
library(magrittr)
setwd("~/Desktop/RevisionAnalysis/")
FRED <- read.csv("virus_modelh_27Aug2026_predictions.csv")
DATA <- read.csv("npc1prediction_26August2026.csv")
FRED %<>% 
  left_join(DATA[, c("binomial", "bio_afrotropical")], by = c("species" = "binomial"))
ANAM <- lapply(1:11, function(i) {
  FRED %>%
    filter(family %in% c("Emballonuridae", "Hipposideridae", "Molossidae", "Miniopteridae", "Pteropodidae", "Rhinolophidae", "Phyllostomidae", "Vespertilionidae")) %>%
    filter(virus == c("BDBV", "BOMV", "DEHV", "EBOV", "LLOV", "MARV", "MLAV", "RAVV", "RESV", "SUDV", "TAFV")[i]) %>%
    arrange(desc(pred_value)) %$%
    species
})
FPLT <- foreach(i = 1:11) %do% {
  FRED %>%
    filter(family %in% c("Emballonuridae", "Hipposideridae", "Molossidae", "Miniopteridae", "Pteropodidae", "Rhinolophidae", "Phyllostomidae", "Vespertilionidae"),
           virus %in% c("BDBV", "BOMV", "DEHV", "EBOV", "LLOV", "MARV", "MLAV", "RAVV", "RESV", "SUDV", "TAFV")[i]) %>%
    mutate(pred_cat = cut(pred_value, breaks = c(seq(0, 350, 50), 415), include.lowest = T, labels = c("0 - 50", "50 - 100", "100 - 150", "150 - 200", "200 - 250", "250 - 300", "300 - 350", "350 - 415"))) %>%
    ggplot() +
    geom_bar(stat = "identity",
             aes(x = species,
                 y = pred_value,
                 fill = pred_cat,
                 color = pred_cat),
             width = 1,
             linewidth = 0.05,
             show.legend = T) +
    scale_fill_viridis_d(option = "B",
                         limits = c("0 - 50", "50 - 100", "100 - 150", "150 - 200", "200 - 250", "250 - 300", "300 - 350", "350 - 415"),
                         drop = F) +
    scale_color_viridis_d(option = "B",
                          limits = c("0 - 50", "50 - 100", "100 - 150", "150 - 200", "200 - 250", "250 - 300", "300 - 350", "350 - 415"),
                          drop = F) +
    gghighlight(use_direct_label = F) +
    facet_wrap(~ family, 
               nrow = 8, strip.position = "right") +
    scale_x_discrete(limits = ANAM[[i]],
                     expand = c(0, 0)) +
    labs(x = NULL,
         y = "Predicted Binding Strength",
         title = c("BDBV", "BOMV", "DEHV", "EBOV", "LLOV", "MARV", "MLAV", "RAVV", "RESV", "SUDV", "TAFV")[i],
         fill = "Predicted\nBinding Strength",
         color = "Predicted\nBinding Strength") +
    scale_y_continuous(expand = expansion(mult = c(0, 0.1)),
                       limits = c(0, 415)) +
    theme(axis.text.x = element_blank(),
          axis.ticks.x = element_blank(),
          strip.background = element_rect(color = "black",
                                          fill = "seashell"),
          panel.border = element_rect(fill = "transparent",
                                      color = "black"),
          panel.background = element_rect(color = "black",
                                          fill = "white"),
          strip.text.y.right = element_text(size = 7, angle = 0),
          plot.title = element_text(hjust = 0.5, size = 9),
          panel.spacing.y = unit(0, "lines"),
          plot.margin = margin(0, 0, 0, 0, "pt"),
          axis.text = element_text(size = 8),
          axis.title = element_text(size = 9),
          legend.position = "bottom")
}
for(i in 2:11) {
  FPLT[[i]] <- FPLT[[i]] + theme(axis.text.y = element_blank(),
                                 axis.ticks.y = element_blank(),
                                 axis.title.y = element_blank())
}
for(i in 1:10) {
  FPLT[[i]] <- FPLT[[i]] + theme(strip.background = element_blank(),
                                 strip.text.y.right = element_blank())
}
FPLT <- wrap_plots(FPLT, nrow = 1) + plot_layout(guides = "collect") & theme(legend.position = "bottom")
ggsave(plot = FPLT, "S8FigureModelH.png", units = "in", width = 18, height = 8)
alt <- FRED %>%
  filter(family %in% c("Emballonuridae", "Hipposideridae", "Molossidae", "Miniopteridae", "Pteropodidae", "Rhinolophidae", "Phyllostomidae", "Vespertilionidae"),
         virus %in% c("BDBV", "BOMV", "DEHV", "EBOV", "LLOV", "MARV", "RAVN", "RESV", "TAFV")[4]) %>%
  mutate(pred_cat = cut(pred_value, breaks = seq(0, 400, 50), include.lowest = T, labels = c("0 - 50", "50 - 100", "100 - 150", "150 - 200", "200 - 250", "250 - 300", "300 - 350", "350 - 400")))
MAXS <- do.call(rbind, lapply(unique(alt$family)[-2], function(i) alt[alt$pred_value == max(alt[alt$bio_afrotropical == 1 & alt$family == i, "pred_value"]) & alt$family == i & alt$bio_afrotropical == 1, ]))

alt[alt$pred_value == max(alt[alt$bio_afrotropical == 1 & alt$family == "Phyllostomidae", "pred_value"]) & alt$family == "Phyllostomidae" & alt$bio_afrotropical == 1, ]
EPLT <- FRED %>%
  filter(family %in% c("Emballonuridae", "Hipposideridae", "Molossidae", "Miniopteridae", "Pteropodidae", "Rhinolophidae", "Phyllostomidae", "Vespertilionidae"),
         virus %in% c("BDBV", "BOMV", "DEHV", "EBOV", "LLOV", "MARV", "RAVN", "RESV", "TAFV")[4]) %>%
  mutate(pred_cat = cut(pred_value, breaks = seq(0, 400, 50), include.lowest = T, labels = c("0 - 50", "50 - 100", "100 - 150", "150 - 200", "200 - 250", "250 - 300", "300 - 350", "350 - 400"))) %>%
  ggplot() +
  geom_bar(stat = "identity",
           aes(x = species,
               y = pred_value,
               fill = pred_cat,
               color = pred_cat),
           width = 1,
           linewidth = 0.05,
           show.legend = T) +
  scale_fill_viridis_d(option = "B",
                       limits = c("0 - 50", "50 - 100", "100 - 150", "150 - 200", "200 - 250", "250 - 300", "300 - 350", "350 - 400"),
                       drop = F) +
  scale_color_viridis_d(option = "B",
                        limits = c("0 - 50", "50 - 100", "100 - 150", "150 - 200", "200 - 250", "250 - 300", "300 - 350", "350 - 400"),
                        drop = F) +
  gghighlight(use_direct_label = F, unhighlighted_params = list(fill = "grey70")) +
  facet_wrap(~ family, 
             nrow = 4) +
  ggrepel::geom_label_repel(data = MAXS,
                            aes(x = species,
                                y = pred_value,
                                label = species,
                                fill = pred_cat), fontface = "italic", min.segment.length = 0, nudge_x = 3, size = 2.5, show.legend = F) +
  scale_x_discrete(limits = ANAM[[4]],
                   expand = c(0, 0),
                   guide = guide_axis(angle = 90)) +
  labs(x = NULL,
       y = "Predicted Binding Strength",
       fill = "Predicted\nBinding Strength",
       color = "Predicted\nBinding Strength") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1)),
                     limits = c(0, 400)) +
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank(),
        strip.background = element_rect(color = "black",
                                        fill = "seashell"),
        panel.border = element_rect(fill = "transparent",
                                    color = "black"),
        panel.background = element_rect(color = "black",
                                        fill = "white"),
        plot.title = element_text(hjust = 0.5),
        legend.position = "bottom")
ggsave(plot = EPLT, "Figure4WideModelH.png", units = "in", width = 8, height = 6)
