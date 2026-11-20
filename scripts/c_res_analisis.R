###
#Results analysis 
##

#libraries
library(tidyverse)
library(tidybayes)
library(ggeasy)

#load data
res <-
  readRDS("results/res.rds")

glimpse(res)

#data cleaning
results <-
  res |> 
  mutate(ig = factor(income_group),
         var = factor(variable)) |> 
  select(1, ig, var, effect)

#plot theme
theme_set(theme_classic())

## fig:3 population elasticities ##
#data frame
pop <-
  results |> 
  filter(var == "pop")

#pop plot
pop |> 
  ggplot(aes(ig, effect,
             fill = after_stat(y > 0))) +
  stat_halfeye(.width = c(.80, .95)) +
  geom_hline(yintercept = 0, lty = 2) +
  labs(#title = "Population elasticity",
       x = "Income group",
       y = "Elasticity") +
  scale_fill_manual(values = c("gray80", "skyblue")) +
  theme(legend.position = "none") +
  easy_all_text_size(size = 10)

#save figure
ggsave("f3.jpg", units="cm", width = 12, height= 12)

## fig:4 staples and nonstaples ##
#data frame
food_df <-
  results |> 
  filter(var %in% c("staples", "non_staples"))

# f4 axis labels
food_df |> 
  mutate(
    var = factor(
      var,
      levels = c("non_staples", "staples"),
      labels = c("Non-staples", "Staples")
    )
  ) |> 
  ggplot(aes(ig, effect,
             fill = after_stat(y > 0))) +
  facet_wrap(vars(var)) +
  stat_halfeye(.width = c(.80, .95)) +
  geom_hline(yintercept = 0, lty = 2) +
  labs(x = "Income group",
       y = "Elasticity") +
  scale_fill_manual(values = c("gray80", "skyblue")) +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1),
    strip.background = element_blank()
  ) +
  easy_all_text_size(size = 13)

#save image
ggsave("f4.jpg", units="cm", width = 12, height= 12)

## f5: deforestation sources

#df growth rates
growth_rates <- 
  readRDS("data/growth_rates.rds")

glimpse(growth_rates)

#income group as factor
growth_rates <-
  growth_rates |> 
  mutate(
    ig = factor(paste0("ig", income_group), levels = paste0("ig", sort(unique(income_group))))
  ) |> 
  select(ig, pop_gr, cer_gr, ns_gr)

#groth long
df_growth_long <- 
  growth_rates %>%
  pivot_longer(
    cols = c(pop_gr, cer_gr, ns_gr),
    names_to = "elasticity",
    values_to = "growth_rate"
  ) %>%
  mutate(
    var = case_when(
      elasticity == "pop_gr"  ~ "pop",
      elasticity == "cer_gr"  ~ "staples",
      elasticity == "ns_gr" ~ "non_staples"
    )
  ) %>%
  select(ig, var, growth_rate)

#join data frame
df <-
  results |> 
  left_join(df_growth_long, by = c("ig", "var")) |> 
  mutate(
    effect_s = effect * growth_rate,
    source = factor(var, 
                    levels = c("pop", "staples", "non_staples"))
  )

#custom colors
custom_colors <- 
  c("#D55E00", 
    "#0072B2", 
    "#CC79A7")

#plot
df |> 
  # plot axis
  ggplot(aes(effect_s, 
         #col = source, 
         fill = source)) +
  #facets
  facet_wrap(vars(ig), 
             scales = "free_y") +
  #geometry
  geom_histogram(alpha = 0.5, 
                 bins = 300) +
  #reference line
  geom_vline(xintercept = 0,
             lty = 2) +
  #custom color
  scale_fill_manual(labels = c("population","staples","non-staples"),
                    values = custom_colors) +
  # axis and legend appeareance
  labs(y = " ",
       x = "Agricultural land expansion (%)") +
  easy_remove_y_axis() +
  easy_legend_at("bottom")

#save image
#ggsave("f5.jpg",units="cm", width = 12, height = 12)

# alternativa f5
df |>
  mutate(
    source = factor(
      var,
      levels = c("non_staples", "staples", "pop"),
      labels = c("Non-staples", "Staples", "Population")
    )
  ) |>
  ggplot(aes(x = effect_s, y = source, color = source)) +
  facet_wrap(vars(ig), nrow = 3) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  stat_pointinterval(.width = c(0.80, 0.95), position = position_dodge(width = 0.5)) +
  scale_color_manual(
    breaks = c("Population", "Staples", "Non-staples"),
    values = c(
      "Population" = "#D55E00",
      "Staples" = "#0072B2",
      "Non-staples" = "#CC79A7"
    )
  ) +
  labs(
    x = "Implied annual agricultural land expansion (%)",
    y = NULL,
    color = "Source"
  ) +
  theme_classic() +
  theme(
    legend.position = "bottom",
    strip.background = element_blank()
  )

#save image
ggsave("f5.jpg",units="cm", width = 12, height = 12)

