library(terra)
library(data.table)
library(ggplot2)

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

## FIXME: calculate proper cut breaks!!!
tab[, anom_cat := cut(anom, c(-15, -10, -5, 0, 5, 10, 15)), by = "model"]

jnk = xtabs(~ anom_cat + wtype, data = tab)
jnk = xtabs(~ anom_cat + wtype, data = tab)
assoc(jnk, shade = TRUE)

ggplot(
  data = tab
  , mapping = aes(x = as.factor(wtype), y = anom, fill = model)
) +
  geom_boxplot() +
  facet_wrap(~decade)
