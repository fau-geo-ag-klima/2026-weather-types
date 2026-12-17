library(terra)
library(data.table)
library(ggplot2)
library(dplyr)

selected_models = c(
  "ACCESS-CM2"
  , "CanESM5"
  , "HadGEM3-GC31-LL"
  , "UKESM1-0-LL"
)

variable = "tmax"

tab = rbindlist(
  lapply(
    selected_models
    , \(gcm) {
      
      stck = terra::rast(
        sprintf(
          "data/south_germany/%s/%s_clip.tif"
          , variable
          , gcm
        )
      )
      
      wgts = stck[[1]]
      terra::values(wgts) = remote::getWeights(stck)
      
      wmean_df = data.table(
        terra::global(stck, fun = "mean", weights = wgts)
        , terra::global(stck, fun = "sd")
      )
      
      names(wmean_df) = gsub("weighted_", "w", names(wmean_df))
      
      type_df = fread(
        sprintf(
          "data/types/%s_types.csv"
          , gcm
        )
      )
      
      # create object variable_df for ploting
      cbind(type_df, wmean_df)
      
    }
  )
)

tab[, decade := (as.integer(format(date, "%Y")) - 1) %/% 10 * 10]
tab[, dec_mean := mean(wmean), by = c("model", "decade")]
tab[, anom := wmean - dec_mean]

## EACH MODEL ===============
lapply(
  split(tab, by = "model")
  , \(mod_tab) {
    mod_tab[, anom_cat := cut(anom, quantile(anom))]
    jnk = xtabs(~ anom_cat + wtype, data = mod_tab)
    vcd::assoc(jnk, shade = TRUE, main = unique(mod_tab$model))
  }
)

## ALL MODELS ===============

## we calculate quantiles over all models, so that we get a consistent agreement
## on the most relevant weather type.
tab[, anom_cat := cut(anom, quantile(anom))]

jnk = xtabs(~ anom_cat + wtype, data = tab)
jnk = xtabs(~ anom_cat + wtype, data = tab)
vcd::assoc(jnk, shade = TRUE)


freq_tab = tab[, .N, by = c("wtype", "model", "decade")]
freq_tab[, f := N / sum(N), by = c("model", "decade")]

n_dec <- n_distinct(freq_tab$decade)   # 14
bw    <- 0.9 / n_dec    

freq_tab2 <- freq_tab |>
  mutate(
    wtype_f = factor(wtype),
    dec_i   = dense_rank(decade),      # 1..14
    xpos    = as.numeric(wtype_f) + (dec_i - (n_dec + 1) / 2) * bw
  )

ggplot(freq_tab2, aes(x = xpos, y = f)) +
  geom_col(aes(fill = decade), width = bw) +
  geom_smooth(
    aes(group = wtype_f),
    method = "lm", se = FALSE,
    colour = "red", linewidth = 0.7
  ) +
  scale_x_continuous(
    breaks = seq_along(levels(freq_tab2$wtype_f)),
    labels = levels(freq_tab2$wtype_f)
  ) +
  scale_fill_continuous(palette = "Mako", transform = "reverse") +
  # facet_wrap(~model) +
  labs(x = "wtype") +
  theme_minimal()
  # 
# ggplot(
#   data = freq_tab
#   , mapping = aes(
#     x = as.factor(wtype)
#     , y = N
#     , fill = decade
#     , group = decade
#   )
# ) +
#   geom_col(position = "dodge") +
#   geom_smooth(mapping = aes(x = decade, y = N, group = decade)) +
#   facet_wrap(~model) +
#   scale_fill_continuous(palette = "Mako")
