packages <- c("tidyverse", "magrittr", "patchwork", "gghighlight", "ggtext", "foreach", "reshape2", "ggh4x")
sapply(packages, library, character.only = T)
setwd("~/Desktop/Models")
PRED <- read.csv("virus_modelh_07Oct2026_preds.csv")
PRED %>%
  filter(dataset == "Valid_Species",
         #!virus %in% c("DEHV","MARV", "RAVV"),
         abs_delta > 50) %$%
  virus %>% table()
SUMM <- PRED %>%
  group_by(dataset, virus) %>%
  summarise(n = n(),
            mean_bias = mean(delta),
            mae = mean(abs_delta),
            rmse = sqrt(mean(delta^2)),
            rsq = cor(virus_auc, mean_pred)^2,
            Spearman = cor(virus_auc, mean_pred, method = "spearman"),
            Pearson = cor(virus_auc, mean_pred, method = "pearson"),
            n_outlier = sum(abs_delta > 50),
            .groups = "drop") %>%
  arrange(virus, dataset)
SUMM %<>%
  filter(!virus %in% c("DEHV", "MARV", "RAVV", "LLOV", "MLAV") & dataset == "Valid_Species" | dataset == "Valid_Virus") %>%
  mutate(label = paste0("RMSE = ", round(rmse, 2), "<br>R<sup>2</sup> = ", round(rsq, 3)))
SUMM %<>%
  filter(dataset == "Valid_Species") %>%
  mutate(label = paste0("RMSE = ", round(rmse, 2), "<br>R<sup>2</sup> = ", round(rsq, 3)))

PRED %>%
  filter(dataset == "Valid_Species") %>%
  mutate(delta_cat = cut(delta, c(-195, seq(-100, 100, 25), 220), labels = c("< (100)", "(100) - (75)", "(75) - (50)", "(50) - (25)", "(25) - 0", "0 - 25", "25 - 50", "50 - 75", "75 - 100", "> 100"))) %>%
  ggplot() +
  geom_point(aes(x = virus_auc,
                 y = mean_pred,
                 color = delta_cat),
             size = 2.5,
             key_glyph = "rect") +
  geom_abline(intercept = 0,
              slope = 1) +
  scale_color_manual(values = rev(RColorBrewer::brewer.pal(10, "RdBu"))) +
  scale_x_continuous(breaks = seq(0, 450, 100),
                     minor_breaks = seq(0, 450, 50),
                     limits = c(0, 450),
                     expand = c(0, 0)) +
  scale_y_continuous(breaks = seq(0, 450, 100), 
                     minor_breaks = seq(0, 450, 50),
                     limits = c(0, 450),
                     expand = c(0, 0)) +
  geom_richtext(data = SUMM, 
                aes(x = -Inf,
                    y = 400,
                    label = label),
                fill = "transparent",
                label.color = "transparent",
                hjust = -0.05,
                size = 3) +
  labs(x = "Observed",
       y = "Predicted",
       color = "Deviance") +
  #gghighlight(dataset == "2_Static_Valid", calculate_per_facet = T) +
  facet_wrap(~virus) +
  theme(aspect.ratio = 1,
        panel.background = element_rect(fill = "white",
                                        color = "grey50"),
        panel.grid.major = element_line(color = "grey85"),
        panel.grid.minor = element_line(color = "grey95"),
        strip.background = element_rect(fill = "seashell",
                                        color = "black"),
        strip.text = element_text(face = "bold"),
        panel.border = element_rect(fill = "transparent",
                                    color = "black")) +
  guides(color = guide_legend(ncol = 2))
ggsave("ModelH_validationR.svg", units = "in", width = 9, height = 7) 


SUMM %>%
  select(-label, -mae) %>%
  rename(RMSE = "rmse", "R^2^" = "rsq") %>%
  mutate(dataset = "1") %>%
  reshape2::melt(c("dataset", "virus", "n", "mean_bias")) %>%
  mutate(value = as.numeric(as.character(value))) %>%
  ggplot() +
  geom_tile(data = ~ subset(., variable == "RMSE"),
            aes(x = dataset, 
                y = virus,
                fill_rmse = value),
            color = "black",
            show.legend = T) +
  geom_tile(data = ~ subset(., variable == "R^2^"),
            aes(x = dataset, 
                y = virus,
                fill_rsq = value),
            color = "black",
            show.legend = T) +
  geom_tile(data = ~ subset(., variable == "Spearman"),
            aes(x = dataset, 
                y = virus,
                fill_spear = value),
            color = "black",
            show.legend = T) +
  geom_tile(data = ~ subset(., variable == "Pearson"),
            aes(x = dataset, 
                y = virus,
                fill_pears = value),
            color = "black",
            show.legend = T) +
  geom_text(aes(x = dataset,
                y = virus,
                label = round(value, 2)),
            size = 6) +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  facet_grid(~variable) +
  scale_fill_multi(
    aesthetics = c("fill_rmse", "fill_rsq", "fill_spear", "fill_pears"),
    colors = list(
      c("#000004FF", "#180F3EFF", "#451077FF", "#721F81FF", "#9F2F7FFF", "#CD4071FF", "#F1605DFF", "#FD9567FF", "#FEC98DFF", "#FCFDBFFF"),
      c("#440154FF", "#482878FF", "#3E4A89FF", "#31688EFF", "#26828EFF", "#1F9E89FF", "#35B779FF", "#6DCD59FF", "#B4DE2CFF", "#FDE725FF"),
      c("#0B0405FF", "#28192FFF", "#3B2F5EFF", "#40498EFF", "#366A9FFF", "#348AA6FF", "#38AAACFF", "#54C9ADFF", "#A0DFB9FF", "#DEF5E5FF"),
      c("#0D0887FF", "#47039FFF", "#7301A8FF", "#9C179EFF", "#BD3786FF", "#D8576BFF", "#ED7953FF", "#FA9E3BFF", "#FDC926FF", "#F0F921FF")
    ),
    limits = list(c(0, 75), c(0, 1), c(0, 1), c(0, 1))) +
  labs(x = NULL,
       y = NULL) +
    #breaks = rep(list(seq(0, 20, 5)), 8)) 
  theme(aspect.ratio = 8/1,
        axis.text.x = element_blank(),
        axis.ticks.x = element_blank(),
        axis.text.y = element_text(face = "bold", size = 12),
        panel.background = element_rect(fill = "white",
                                        color = "grey50"),
        strip.background = element_rect(fill = "seashell",
                                        color = "black"),
        strip.text = element_markdown(face = "bold", size = 12),
        panel.border = element_rect(fill = "transparent",
                                    color = "black"),
        legend.position = "none") +
  guides(color = guide_legend(ncol = 2))
ggsave("ModelValidationHeatH.png", units = "in", width = 6, height = 8.5)

