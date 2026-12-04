FILO <- read.csv("~/Desktop/Filovirus/Jordan_Updated_Ebola.csv")[-1, ] %>%
  mutate(cfr = Deaths/Cases) %>%
  filter(Data.type != "Antibody",
         Virus != "") %>%
  st_as_sf(coords = c("Longitude", "Latitude"), crs = 4326) 
AFR <- rnaturalearth::ne_countries(scale = "large", returnclass = "sf")
ggplot() +
  geom_sf(data = AFR,
          fill = "bisque2") +
  geom_sf(data = FILO,
          aes(fill = Virus),
          shape = 21,
          size = 3) +
  coord_sf(xlim = c(-25, 105),
           ylim = c(-40, 55)) +
  scale_fill_manual(values = rcartocolor::carto_pal(10, "Safe"))

set.seed(3)
PLT1 <- FILO %>%
  filter(Virus %in% c("TAFV", "SUDV", "MARV", "EBOV", "BDBV")) %>%
  # mutate(case_cat = cut(Cases, c(1, 5, 25, 50, 100, 300, 500, 5000, 30000), include.lowest = T)) %>%
  mutate(case_cat = cut(Cases, c(1, 10, 50, 100, 200, 500, 1000, 30000), include.lowest = T)) %>%
  filter(!is.na(case_cat)) %>%
  ggplot() +
  geom_beeswarm(aes(x = Year,
               y = Virus,
               fill = cfr,
               size = case_cat,
               group = NA),
               cex = 3,
             shape = 21, show.legend = F) +
  scale_x_continuous(breaks = seq(1970, 2025, 5),
                     guide = guide_axis(angle = 60, position = "top")) +
  scale_size_manual(drop = F,
                    values = c(1, 1.5, 2, 2.5, 3, 4, 6, 10),
                    guide = guide_legend(ncol = 3),
                    labels = c("1 - 10", "10 - 50", "50 - 100", "100 - 200", "200 - 500", "500 - 1,000", "> 1,000"),
                    name = "Cases") +
  scale_fill_viridis_c(option = "C",
                       name = "Case Fatality Rate (%)",
                       guide = guide_colorbar(direction = "horizontal",
                                              frame.colour = "black",
                                              ticks = T,
                                              ticks.colour = "black",
                                              barwidth = 8,
                                              title.position = "top"),
                       breaks = seq(0, 1, 0.2)) +
  theme(panel.background = element_rect(color = "transparent",
                                        fill = "white"),
        panel.border = element_rect(color = "black",
                                    fill = "transparent"),
        panel.grid.major = element_line(color = "grey90"),
        panel.grid.minor = element_line(color = "grey95"),
        legend.position = "bottom")
PLT2 <- FILO %>%
  filter(Virus %in% c("TAFV", "SUDV", "MARV", "EBOV", "BDBV")) %>%
  group_by(Year) %>%
  summarise(Cases = sum(Cases, na.rm = T),
            Deaths = sum(Deaths, na.rm = T),
            CFR = Deaths/Cases,
            num = n()) %>%
  mutate(case_cat = cut(Cases, c(1, 10, 50, 100, 200, 500, 1000, 30000), include.lowest = T)) %>%
  filter(!is.na(case_cat)) %>%
  mutate(Virus = "Total") %>%
  ggplot() +
  geom_point(aes(x = Year,
                 y = Virus,
                 size = case_cat,
                 fill = CFR),
             shape = 21) +
  scale_x_continuous(breaks = seq(1970, 2025, 5),
                     guide = guide_axis(angle = 60, position = "top")) +
  scale_size_manual(values = c(1, 1.5, 2, 2.5, 3, 4, 6, 10),
                    guide = guide_legend(ncol = 3),
                    labels = c("1 - 10", "10 - 50", "50 - 100", "100 - 200", "200 - 500", "500 - 1,000", "> 1,000"),
                    name = "Cases") +
  scale_fill_viridis_c(option = "C",
                       name = "Case Fatality Rate (%)",
                       guide = guide_colorbar(direction = "horizontal",
                                              frame.colour = "black",
                                              ticks = T,
                                              ticks.colour = "black",
                                              barwidth = 8,
                                              title.position = "top"),
                       limits = c(0, 1),
                       breaks = seq(0, 1, 0.2)) +
  labs(x = NULL,
       y = NULL) +
  theme(panel.background = element_rect(color = "transparent",
                                        fill = "white"),
        panel.border = element_rect(color = "black",
                                    fill = "transparent"),
        panel.grid.major = element_line(color = "grey90"),
        panel.grid.minor = element_line(color = "grey95"),
        legend.position = "bottom",
        axis.text.x = element_blank(),
        axis.ticks.x = element_blank(),
        plot.margin = margin(0, 0, 0, 0, "pt"))
PLTS <- PLT1/PLT2 + plot_layout(heights = c(1, 1/6), guides = "collect") & theme(legend.position = "bottom")
ggsave(plot = PLTS, "~/Desktop/Filovirus/FiloOutbreaksR.png", units = "px", width = 1750, height = 1359.375)
