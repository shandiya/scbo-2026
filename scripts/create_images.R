# libarries, config, options
library(galah)
library(tidyverse)
library(ggridges)
library(showtext)
library(grid)

galah_config(atlas = "GBIF",
             email = Sys.getenv("GBIF_EMAIL"),
             username = Sys.getenv("GBIF_USERNAME"),
             password = Sys.getenv("GBIF_PWD"), 
             verbose = FALSE)

font_add_google("Roboto", "roboto")
showtext_auto()

# title -----
regions <- search_all(fields, "gbifRegion") |> 
  show_values() |> 
  pull(gbifRegion)

counts_by_region <- regions |> 
  map(\(x) galah_call() |> 
        filter(gbifRegion == x) |> 
        group_by(country) |> 
        atlas_counts() |> 
        mutate(region = x)) |> 
  bind_rows()

write_csv(counts_by_region, "data/counts_by_region.csv")
counts_by_region <- read_csv("data/counts_by_region.csv")

region_counts_tidied <- counts_by_region |> 
  mutate(dummy_var = 1) |> 
  group_by(region) |> 
  arrange(country) |> 
  mutate(dummy_country = 1:n()) |> 
  ungroup() |> 
  mutate(region = str_replace(region, "_", " "),
         region = str_to_title(region)) 

region_order <- region_counts_tidied |> 
  count(region) |> 
  arrange(`n`) |> 
  pull(region)

region_counts_tidied |> 
  ggplot(aes(x = dummy_country, 
             y = dummy_var, 
             size = count, 
             colour = region)) +
  geom_hline(aes(yintercept = dummy_var),
             linetype = "dotted", 
             linewidth = 0.5, 
             colour = "#ababab",
             alpha = 0.3) +
  geom_point(alpha = 0.8) +
  facet_grid(~factor(region, levels = region_order) ~ .) +
  scale_size(range = c(3, 25)) +
  scale_colour_manual(values = c("#ad2e24", 
                                 "#2364aa",
                                 "#90a955",
                                 "#540804",
                                 "orange", 
                                 "#04395e",
                                 "#4f772d")) +
  coord_cartesian(clip = "off") +
  scale_x_reverse() +
  theme_void() +
  theme(legend.position = "none",
        text = element_text(family = "roboto", 
                            hjust = 0,
                            size = 36,
                            colour = "#ababab"),
        plot.margin=unit(c(1,0,0,0), "cm"))

ggsave("images/title.png", height = 5, width = 12, units = "in")


# acknowledgement ------ 
# In Naarm it is garrawang (Kangaroo Apple season): The weather is very
# changeable and there are lots of summer storms. Goannas are active, bunjil
# (wedge-tailed eagles) are breeding, and there is fruit on the kangaroo apple
# bushes. The days are long with short nights.

roo_apple_counts <- galah_call() |> 
  identify("solanum aviculare") |> 
  group_by(country, month) |> 
  atlas_counts()

write_csv(roo_apple_counts, "data/roo_apple_counts.csv")
roo_apple_counts <- read_csv("data/roo_apple_counts.csv")

roo_apple_counts |> 
  filter(country %in% c("AU", "NZ")) |> 
  ggplot(aes(x = count, 
             y = country)) +
  geom_density_ridges(scale = 2.5,
                      fill = linearGradient(c("#19658f", "#E9F1F5"), group = FALSE),
                      colour = "#19658f",
                      linewidth = 0.1) +
  coord_cartesian(clip = "off") +
  theme_void() +
  theme(plot.margin = margin(0.5, 0, 0, 0, "cm"))

ggsave("images/acknowledgement.png", width = 6, height = 1.5, units = "in")
