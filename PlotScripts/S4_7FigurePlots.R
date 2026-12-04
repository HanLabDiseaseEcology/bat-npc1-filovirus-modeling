library(ggh4x)
library(mgcv)
PRED <- read.csv("npc1prediction_26August2026.csv") %>%
  filter(!is.na(pco_1))
alt <- read.csv("virus_modelh_07Oct2026_shap.csv")
alt <- rbind(read.csv("ebov_mammphylo_11July2024_shap.csv") %>%
               mutate(virus = "ebov"),
             read.csv("bdbv_mammphylo_16Aug2024_shap.csv") %>%
               mutate(virus = "bdbv"),
             read.csv("bomv_mammphylo_16July2024_shap.csv") %>%
               mutate(virus = "bomv"),
             read.csv("tafv_mammphylo_19Aug2024_shap.csv") %>%
               mutate(virus = "tafv"),
             read.csv("restv_mammphylo_22Aug2024_shap.csv") %>%
               mutate(virus = "restv"),
             read.csv("marv_mammphylo_08Jan2025_shap.csv") %>%
               mutate(virus = "marv"),
             read.csv("llov_mammphylo_20Dec2024_shap.csv") %>%
               mutate(virus = "llov"),
             read.csv("sudv_mammphylo_23Aug2024_shap.csv") %>%
               mutate(virus = "sudv"),
             read.csv("mlav_mammphylo_9Sep2024_shap.csv") %>%
               mutate(virus = "mlav"),
             read.csv("ravn_mammphylo_09Jan2025_shap.csv") %>%
               mutate(virus = "ravn"),
             read.csv("dehv_mammphylo_08Jul2025_shap.csv") %>%
               mutate(virus = "dehv"))
alt %<>%
  group_by(variable, bat_id, species, family, virus) %>%
  summarise(value = mean(value, na.rm = T),
            rfvalue = mean(rfvalue, na.rm = T)) %>%
  ungroup() %>%
  data.frame()
MDD <- read.csv("~/Downloads/MDD/MDD_v2.3_6836species.csv") 
MDD %<>%
  filter(order == "Chiroptera") %>%
  dplyr::select(genus, subfamily, tribe) %>%
  distinct()
PRED %<>%
  mutate(genus = sapply(strsplit(PRED$binomial, " "), "[", 1)) %>%
  left_join(MDD, by = "genus") %>%
  mutate(subfamily = case_when(genus == "Chaerephon" ~ "Molossinae",
                               genus == "Micropteropus" ~ "Epomophorinae",
                               genus == "Lissonycteris" ~ "Epomophorinae",
                               family == "Hipposideridae" ~ "",
                               family == "Miniopteridae" ~ "",
                               family == "Rhinolophidae" ~ "",
                               T ~ subfamily),
         tribe = case_when(subfamily == "Taphozoinae" ~ "",
                           subfamily == "Molossinae" ~ "",
                           genus == "Tomopeas" ~ "",
                           genus == "Carollia" ~ "",
                           subfamily == "Glyphonycterinae" ~ "",
                           family == "Rhinolophidae" ~ "",
                           family == "Miniopteridae" ~ "",
                           family == "Hipposideridae" ~ "",
                           subfamily == "Lonchorhininae" ~ "",
                           subfamily == "Macrotinae" ~ "",
                           subfamily == "Micronycterinae" ~ "",
                           genus == "Rhinophylla" ~ "",
                           genus == "Eidolon" ~ "",
                           genus == "Micropteropus" ~ "Epomophorini",
                           genus == "Lissonycteris" ~ "Myonycterini",
                           subfamily == "Macroglossusinae" ~ "",
                           genus == "Notopteris" ~ "",
                           subfamily == "Nyctimeninae" ~ "",
                           subfamily == "Kerivoulinae" ~ "",
                           subfamily == "Murininae" ~ "",
                           subfamily == "Myotinae" ~ "",
                           T ~ tribe))
COLS <- RColorBrewer::brewer.pal(8, "Dark2")
STRP <- strip_nested(background_y = elem_list_rect(fill = c(alpha(COLS, 0.5), alpha(c(COLS[1], COLS[1], COLS[2], COLS[3], COLS[4], COLS[4], rep(COLS[5], 11), rep(COLS[6], 8), COLS[7], rep(COLS[8], 4)), 0.5), alpha(c(rep(COLS[1], 3), COLS[2], COLS[3], rep(COLS[4], 2), rep(COLS[5], 17), rep(COLS[6], 17), COLS[7], rep(COLS[8], 11)), 0.5))))

balt <- mgcv::gam(formula = value ~ s(rfvalue, bs = "cs"), data = alt[alt$variable == "pco_4", ])
calt <- PRED[, c("family", "pco_4")] %>%
  #filter(family == "Phyllostomidae") %>%
  rename(rfvalue = 2) %>%
  mutate(fit_values = predict.gam(balt, data.frame(rfvalue = PRED[, "pco_4"]), type = "response", se = F),
         rfcat = cut(rfvalue, breaks = 1000),
         virus = 1,
         fit_cat = cut(fit_values, seq(-15, 21, 4), include.lowest = T))
regions <- data.frame(do.call(rbind, lapply(unique(calt$fit_cat), function(i) {
  calt %>%
    filter(fit_cat == i) %$%
    rfvalue %>%
    range()
})))
colnames(regions) <- c("x1", "x2")
regions <- cbind(regions, y1 = -Inf, y2 = Inf, fill_col = unique(calt$fit_cat))
PRED %>%
  #mutate(genus = sapply(strsplit(PRED$binomial, " "), "[", 1)) %>%
  filter(family %in% c("Pteropodidae", "Molossidae", "Hipposideridae", "Rhinolophidae", "Miniopteridae", "Vespertilionidae", "Phyllostomidae", "Emballonuridae"),
         family == "Phyllostomidae") %>%
  ggplot() +
  geom_rect(data = regions,
            inherit.aes = FALSE,
            mapping = aes(xmin = x1, xmax = x2,
                          ymin = y1, ymax = y2,
                          fill = fill_col),
            color = "transparent",
            alpha = 0.3) +
  geom_jitter(aes(x = pco_4,
                  y = genus,
                  color = family)) +
  scale_fill_brewer(palette = "RdBu") +
  labs(x = "PCo4",
       y = "Genus",
       fill = "SHAP values",
       color = "Family") +
  scale_color_brewer(palette = "Dark2") +
  ggh4x::facet_nested(family + subfamily + tribe ~ ., scales = "free_y", space = "free_y") +
  theme(panel.background = element_rect(fill = "white",
                                        color = "grey50"),
        panel.grid.major = element_line(color = "grey80"),
        panel.grid.minor = element_line(color = "transparent"),
        strip.text.y = element_text(angle = 0),
        strip.background = element_rect(fill = "seashell",
                                        color = "black"),
        panel.spacing.y = unit(0, "lines"),
        panel.border = element_rect(fill = "transparent",
                                    color = "black",
                                    linewidth = 0.25),
        plot.margin = unit(c(0, 0, 0, 0), "pt"),
        axis.text.y = element_text(size = 5)) 
ggsave("PCo4explainerPhylloEBOV.png", units = "in", width = 8, height = 10)

balt <- mgcv::gam(formula = value ~ s(rfvalue, bs = "cs"), data = alt[alt$variable == "pco_17", ])
calt <- PRED[, c("family", "pco_17")] %>%
  rename(rfvalue = 2) %>%
  mutate(fit_values = predict.gam(balt, data.frame(rfvalue = PRED[, "pco_17"]), type = "response", se = F),
         rfcat = cut(rfvalue, breaks = 1000),
         virus = 1,
         fit_cat = cut(fit_values, seq(-15, 21, 4), include.lowest = T))
regions <- data.frame(do.call(rbind, lapply(unique(calt$fit_cat), function(i) {
  calt %>%
    filter(fit_cat == i) %$%
    rfvalue %>%
    range()
})))
colnames(regions) <- c("x1", "x2")
regions <- cbind(regions, y1 = -Inf, y2 = Inf, fill_col = unique(calt$fit_cat))
PRED %>%
  mutate(genus = sapply(strsplit(PRED$binomial, " "), "[", 1)) %>%
  filter(family %in% c("Pteropodidae", "Molossidae", "Hipposideridae", "Rhinolophidae", "Miniopteridae", "Vespertilionidae", "Phyllostomidae", "Emballonuridae"),
         family == "Phyllostomidae") %>%
  ggplot() +
  geom_rect(data = regions,
            inherit.aes = FALSE,
            mapping = aes(xmin = x1, xmax = x2,
                          ymin = y1, ymax = y2,
                          fill = fill_col),
            color = "transparent",
            alpha = 0.3) +
  geom_jitter(aes(x = pco_17,
                  y = genus,
                  color = family)) +
  scale_fill_brewer(palette = "RdBu") +
  labs(x = "PCo17",
       y = "Genus",
       fill = "SHAP values",
       color = "Family") +
  scale_color_brewer(palette = "Dark2") +
  ggh4x::facet_nested(family + subfamily + tribe ~ ., scales = "free_y", space = "free_y") +
  theme(panel.background = element_rect(fill = "white",
                                        color = "grey50"),
        panel.grid.major = element_line(color = "grey80"),
        panel.grid.minor = element_line(color = "transparent"),
        strip.text.y = element_text(angle = 0),
        strip.background = element_rect(fill = "seashell",
                                        color = "black"),
        panel.spacing.y = unit(0, "lines"),
        panel.border = element_rect(fill = "transparent",
                                    color = "black"),
        plot.margin = unit(c(0, 0, 0, 0), "pt"),
        axis.text.y = element_text(size = 5)) 
ggsave("PCo17explainerPhylloEBOV.png", units = "in", width = 8, height = 10)

balt <- mgcv::gam(formula = value ~ s(rfvalue, bs = "cs"), data = alt[alt$variable == "pco_15", ])
calt <- PRED[, c("family", "pco_15")] %>%
  rename(rfvalue = 2) %>%
  mutate(fit_values = predict.gam(balt, data.frame(rfvalue = PRED[, "pco_15"]), type = "response", se = F),
         rfcat = cut(rfvalue, breaks = 1000),
         virus = 1,
         fit_cat = cut(fit_values, seq(-20, 16, 3), include.lowest = T))
regions <- data.frame(do.call(rbind, lapply(unique(calt$fit_cat), function(i) {
  calt %>%
    filter(fit_cat == i) %$%
    rfvalue %>%
    range()
})))
colnames(regions) <- c("x1", "x2")
regions <- cbind(regions, y1 = -Inf, y2 = Inf, fill_col = unique(calt$fit_cat))
PRED %>%
  mutate(genus = sapply(strsplit(PRED$binomial, " "), "[", 1)) %>%
  filter(family %in% c("Pteropodidae", "Molossidae", "Hipposideridae", "Rhinolophidae", "Miniopteridae", "Vespertilionidae", "Phyllostomidae", "Emballonuridae")) %>%
  ggplot() +
  geom_rect(data = regions,
            inherit.aes = FALSE,
            mapping = aes(xmin = x1, xmax = x2,
                          ymin = y1, ymax = y2,
                          fill = fill_col),
            color = "transparent",
            alpha = 0.3) +
  geom_jitter(aes(x = pco_15,
                  y = genus,
                  color = family)) +
  scale_fill_brewer(palette = "RdBu") +
  labs(x = "PCo15",
       y = "Genus",
       fill = "SHAP values",
       color = "Family") +
  scale_color_brewer(palette = "Dark2") +
  ggh4x::facet_nested(family + subfamily + tribe ~ ., scales = "free_y", space = "free_y", strip = STRP) +
  theme(panel.background = element_rect(fill = "white",
                                        color = "grey50"),
        panel.grid.major = element_line(color = "grey80"),
        panel.grid.minor = element_line(color = "transparent"),
        strip.text.y = element_text(angle = 0),
        strip.background = element_rect(fill = "seashell",
                                        color = "black"),
        panel.spacing.y = unit(0, "lines"),
        panel.border = element_rect(fill = "transparent",
                                    color = "black"),
        plot.margin = unit(c(0, 0, 0, 0), "pt"),
        axis.text.y = element_text(size = 5)) 
ggsave("PCo15explainer.png", units = "in", width = 8, height = 20)

balt <- mgcv::gam(formula = value ~ s(rfvalue, bs = "cs"), data = alt[alt$variable == "pco_8", ])
calt <- PRED[, c("family", "pco_8")] %>%
  rename(rfvalue = 2) %>%
  mutate(fit_values = predict.gam(balt, data.frame(rfvalue = PRED[, "pco_8"]), type = "response", se = F),
         rfcat = cut(rfvalue, breaks = 1000),
         virus = 1,
         fit_cat = cut(fit_values, seq(-20, 16, 3), include.lowest = T))
regions <- data.frame(do.call(rbind, lapply(unique(calt$fit_cat), function(i) {
  calt %>%
    filter(fit_cat == i) %$%
    rfvalue %>%
    range()
})))
colnames(regions) <- c("x1", "x2")
regions <- cbind(regions, y1 = -Inf, y2 = Inf, fill_col = unique(calt$fit_cat))
PRED %>%
  mutate(genus = sapply(strsplit(PRED$binomial, " "), "[", 1)) %>%
  filter(family %in% c("Pteropodidae", "Molossidae", "Hipposideridae", "Rhinolophidae", "Miniopteridae", "Vespertilionidae", "Phyllostomidae", "Emballonuridae")) %>%
  ggplot() +
  geom_rect(data = regions,
            inherit.aes = FALSE,
            mapping = aes(xmin = x1, xmax = x2,
                          ymin = y1, ymax = y2,
                          fill = fill_col),
            color = "transparent",
            alpha = 0.3) +
  geom_jitter(aes(x = pco_8,
                  y = genus,
                  color = family)) +
  scale_fill_brewer(palette = "RdBu") +
  labs(x = "PCo8",
       y = "Genus",
       fill = "SHAP values",
       color = "Family") +
  scale_color_brewer(palette = "Dark2") +
  ggh4x::facet_nested(family + subfamily + tribe ~ ., scales = "free_y", space = "free_y", strip = STRP) +
  theme(panel.background = element_rect(fill = "white",
                                        color = "grey50"),
        panel.grid.major = element_line(color = "grey80"),
        panel.grid.minor = element_line(color = "transparent"),
        strip.text.y = element_text(angle = 0),
        strip.background = element_rect(fill = "seashell",
                                        color = "black"),
        panel.spacing.y = unit(0, "lines"),
        panel.border = element_rect(fill = "transparent",
                                    color = "black"),
        plot.margin = unit(c(0, 0, 0, 0), "pt"),
        axis.text.y = element_text(size = 5)) 
ggsave("PCo8explainer.png", units = "in", width = 8, height = 20)

balt <- mgcv::gam(formula = value ~ s(rfvalue, bs = "cs"), data = alt[alt$variable == "pco_4", ])
calt <- PRED[, c("family", "pco_4")] %>%
  rename(rfvalue = 2) %>%
  mutate(fit_values = predict.gam(balt, data.frame(rfvalue = PRED[, "pco_4"]), type = "response", se = F),
         rfcat = cut(rfvalue, breaks = 1000),
         virus = 1,
         fit_cat = cut(fit_values, seq(-20, 16, 3), include.lowest = T))
regions <- data.frame(do.call(rbind, lapply(unique(calt$fit_cat), function(i) {
  calt %>%
    filter(fit_cat == i) %$%
    rfvalue %>%
    range()
})))
colnames(regions) <- c("x1", "x2")
regions <- cbind(regions, y1 = -Inf, y2 = Inf, fill_col = unique(calt$fit_cat))
PRED %>%
  mutate(genus = sapply(strsplit(PRED$binomial, " "), "[", 1)) %>%
  filter(family %in% c("Pteropodidae", "Molossidae", "Hipposideridae", "Rhinolophidae", "Miniopteridae", "Vespertilionidae", "Phyllostomidae", "Emballonuridae")) %>%
  ggplot() +
  geom_rect(data = regions,
            inherit.aes = FALSE,
            mapping = aes(xmin = x1, xmax = x2,
                          ymin = y1, ymax = y2,
                          fill = fill_col),
            color = "transparent",
            alpha = 0.3) +
  geom_jitter(aes(x = pco_8,
                  y = genus,
                  color = family)) +
  scale_fill_brewer(palette = "RdBu") +
  labs(x = "PCo4",
       y = "Genus",
       fill = "SHAP values",
       color = "Family") +
  scale_color_brewer(palette = "Dark2") +
  ggh4x::facet_nested(family + subfamily + tribe ~ ., scales = "free_y", space = "free_y", strip = STRP) +
  theme(panel.background = element_rect(fill = "white",
                                        color = "grey50"),
        panel.grid.major = element_line(color = "grey80"),
        panel.grid.minor = element_line(color = "transparent"),
        strip.text.y = element_text(angle = 0),
        strip.background = element_rect(fill = "seashell",
                                        color = "black"),
        panel.spacing.y = unit(0, "lines"),
        panel.border = element_rect(fill = "transparent",
                                    color = "black"),
        plot.margin = unit(c(0, 0, 0, 0), "pt"),
        axis.text.y = element_text(size = 5)) 
ggsave("PCo4explainer.png", units = "in", width = 8, height = 20)

balt <- mgcv::gam(formula = value ~ s(rfvalue, bs = "cs"), data = alt[alt$variable == "pco_12", ])
calt <- PRED[, c("family", "pco_12")] %>%
  rename(rfvalue = 2) %>%
  mutate(fit_values = predict.gam(balt, data.frame(rfvalue = PRED[, "pco_12"]), type = "response", se = F),
         rfcat = cut(rfvalue, breaks = 1000),
         virus = 1,
         fit_cat = cut(fit_values, seq(-20, 16, 3), include.lowest = T))
regions <- data.frame(do.call(rbind, lapply(unique(calt$fit_cat), function(i) {
  calt %>%
    filter(fit_cat == i) %$%
    rfvalue %>%
    range()
})))
colnames(regions) <- c("x1", "x2")
regions <- cbind(regions, y1 = -Inf, y2 = Inf, fill_col = unique(calt$fit_cat))
PRED %>%
  mutate(genus = sapply(strsplit(PRED$binomial, " "), "[", 1)) %>%
  filter(family %in% c("Pteropodidae", "Molossidae", "Hipposideridae", "Rhinolophidae", "Miniopteridae", "Vespertilionidae", "Phyllostomidae", "Emballonuridae")) %>%
  ggplot() +
  geom_rect(data = regions,
            inherit.aes = FALSE,
            mapping = aes(xmin = x1, xmax = x2,
                          ymin = y1, ymax = y2,
                          fill = fill_col),
            color = "transparent",
            alpha = 0.3) +
  geom_jitter(aes(x = pco_8,
                  y = genus,
                  color = family)) +
  scale_fill_brewer(palette = "RdBu") +
  labs(x = "PCo12",
       y = "Genus",
       fill = "SHAP values",
       color = "Family") +
  scale_color_brewer(palette = "Dark2") +
  ggh4x::facet_nested(family + subfamily + tribe ~ ., scales = "free_y", space = "free_y", strip = STRP) +
  theme(panel.background = element_rect(fill = "white",
                                        color = "grey50"),
        panel.grid.major = element_line(color = "grey80"),
        panel.grid.minor = element_line(color = "transparent"),
        strip.text.y = element_text(angle = 0),
        strip.background = element_rect(fill = "seashell",
                                        color = "black"),
        panel.spacing.y = unit(0, "lines"),
        panel.border = element_rect(fill = "transparent",
                                    color = "black"),
        plot.margin = unit(c(0, 0, 0, 0), "pt"),
        axis.text.y = element_text(size = 5)) 
ggsave("PCo12explainer.png", units = "in", width = 8, height = 20)



PRED %<>%
  mutate(genus = sapply(strsplit(PRED$binomial, " "), "[", 1),
         subfamily = case_when(genus %in% c("Kerivoula", "Phoniscus") ~ "Kerivoulinae",
                               genus %in% c("Eudiscopus", "Myotis", "Submyotodon") ~ "Myotinae",
                               genus %in% c("Murina", "Harpiola", "Harpiocephalus") ~ "Murininae",
                               genus %in% c("Antrozous", "Bauerus", "Rhogeesa", "Arielulus", "Eptesicus", "Glauconycteris", "Hesperoptenus", "Histiotus", "Ia", "Lasionycteris", "Scoteanax", "Scotomanes", "Scotorepens", "Thainycteris", "Rhyneptesicus", "Aeorestes", "Dasypterus", "Lasiurus", "Nycticeius", "Parastrellus", "Perimyotis", "Glischropus", "Nyctalus", "Pipistrellus", "Scotoecus", "Scotozous", "Vansonia", "Barbastella", "Corynorhinus", "Euderma", "Idionycteris", "Otonycteris", "Plecotus", "Scotophilus", "Afronycteris", "Cassistrellus", "Chalinolobus", "Flasistrellus", "Hypsugo", "Laephotis", "Mimetillus", "Mirostrellus", "Neoromicia", "Nycticeinops", "Nyctophilus", "Pharotis", "Philetor", "Pseudoromicia", "Tylonycteris", "Vespadelus", "Vespertilio") ~ "Vespertilioninae",
                               genus %in% c("Aethalops", "Alionycteris", "Balionycteris", "Chironax", "Cynopterus", "Dyacopterus", "Haplonycteris", "Latidens", "Megaerops", "Otopteropus", "Penthetor", "Ptenochirus", "Sphaerias", "Thoopterus") ~ "Cynopterinae",
                               genus %in% c("Eidolon") ~ "Eidolinae",
                               genus %in% c("Aproteles", "Boneia", "Dobsonia", "Harpyionycteris") ~ "Harpyionycterinae",
                               genus %in% c("Nyctimene", "Paranyctimene") ~ "Nyctimeninae",
                               genus %in% c("Acerodon", "Desmalopex", "Mirimiri", "Neopteryx", "Pteralopex", "Pteropus", "Styloctenium") ~ "Pteropodinae",
                               genus %in% c("Casinycteris", "Eonycteris", "Epomophorus", "Epomops", "Hypsignathus", "Megaloglossus", "Myonycteris", "Nanonycteris", "Pilonycteris", "Plerotes", "Rousettus", "Scotonycteris", "Stenonycteris") ~ "Rousettinae",
                               genus %in% c("Macroglossus", "Melonycteris", "Nesonycteris", "Notopteris", "Syconycteris") ~ "Macroglossusinae",
                               genus %in% c("Carollia") ~ "Carolliinae",
                               genus %in% c("Desmodus", "Diaemus", "Diphylla") ~ "Desmodontinae",
                               genus %in% c("Brachyphylla", "Erophylla", "Phyllonycteris", "Anoura", "Choeroniscus", "Choeronycteris", "Dryadonycteris", "Hylonycteris", "Lichonycteris", "Musonycteris", "Scleronycteris", "Glossophaga", "Leptonycteris", "Monophyllus") ~ "Glossophaginae",
                               genus %in% c("Glyphonycteris", "Neonycteris", "Trinycteris") ~ "Glyphonycterinae",
                               genus %in% c("Hsunycteris") ~ "Lonchophyllinae - Hsunycterini",
                               genus %in% c("Lionycteris", "Lonchophylla", "Platalina", "Xeronycteris", "Lonchorhina") ~ "Lonchorhininae",
                               genus == "Macrotus" ~ "Macrotinae",
                               genus %in% c("Lampronycteris", "Micronycteris") ~ "Micronycterinae",
                               genus %in% c("Macrophyllum", "Trachops", "Gardnerycteris", "Lophostoma", "Phylloderma", "Phyllostomus", "Tonatia", "Chrotopterus", "Mimon", "Vampyrum") ~ "Phyllostominae",
                               genus == "Rhinophylla" ~ "Rhinophyllinae",
                               genus %in% c("Ametrida", "Ardops", "Ariteus", "Artibeus", "Centurio", "Chiroderma", "Ectophylla", "Enchisthenes", "Mesophylla", "Phyllops", "Pygoderma", "Platyrrhinus", "Sphaeronycteris", "Stenoderma", "Uroderma", "Vampyressa", "Vampyriscus", "Vampyrodes", "Sturnira") ~ "Stenodermatinae",
                               T ~ family))