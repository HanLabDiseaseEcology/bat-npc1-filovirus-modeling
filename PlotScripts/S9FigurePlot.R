FRED <- read.csv("virus_modelh_27Aug2026_predictions.csv")
ANAM <- lapply(1:11, function(i) {
  FRED %>%
    filter(virus == c("BDBV", "BOMV", "DEHV", "EBOV", "LLOV", "MARV", "MLAV", "RAVV", "RESV", "SUDV", "TAFV")[i]) %>%
    arrange(desc(pred_value)) %$%
    species
})
FPLT <- foreach(i = 1:11) %do% {
  FRED %>%
    filter(family %in% c("Emballonuridae", "Hipposideridae", "Molossidae", "Miniopteridae", "Pteropodidae", "Rhinolophidae", "Phyllostomidae", "Vespertilionidae"),
           virus %in% c("BDBV", "BOMV", "DEHV", "EBOV", "LLOV", "MARV", "MLAV", "RAVV", "RESV", "SUDV", "TAFV")[i]) %>%
    mutate(pred_cat = cut(pred_value, breaks = seq(0, 403.5, 50), include.lowest = T, labels = c("0 - 50", "50 - 100", "100 - 150", "150 - 200", "200 - 250", "250 - 300", "300 - 350", "350 - 400"))) %>%
    ggplot() +
    geom_bar(stat = "identity",
             aes(x = species,
                 y = pred_value,
                 color = pred_cat,
                 fill = pred_cat),
             linewidth = 0.05,
             width = 1,
             show.legend = T) +
    scale_fill_viridis_d(option = "B",
                         limits = c("0 - 50", "50 - 100", "100 - 150", "150 - 200", "200 - 250", "250 - 300", "300 - 350", "350 - 400"),
                         drop = F) +
    scale_color_viridis_d(option = "B",
                          limits = c("0 - 50", "50 - 100", "100 - 150", "150 - 200", "200 - 250", "250 - 300", "300 - 350", "350 - 400"),
                          drop = F) +
    gghighlight(use_direct_label = F) +
    facet_wrap(~ family, 
               nrow = 8) +
    scale_x_discrete(limits = ANAM[[i]],
                     expand = c(0, 0)) +
    labs(x = NULL,
         y = "Predicted Binding Strength",
         title = c("BDBV", "BOMV", "DEHV", "EBOV", "LLOV", "MARV", "MLAV", "RAVV", "RESV", "SUDV", "TAFV")[i],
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
          panel.spacing.y = unit(0, "lines"),
          plot.margin = margin(0, 0, 0, 0, "pt"),
          legend.position = "bottom")
}
for(i in 2:11) {
  FPLT[[i]] <- FPLT[[i]] + theme(axis.text.y = element_blank(),
                                 axis.ticks.y = element_blank(),
                                 axis.title.y = element_blank())
}
wrap_plots(FPLT, nrow = 1) + plot_layout(guides = "collect") & theme(legend.position = "bottom")
ggsave("AllFamilyFiloPreds.png", units = "in", width = 16, height = 9)
