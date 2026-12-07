library(data.table)
library(ggplot2)

quantile_match <- function(A, B) {
  probs <- seq(0, 1, length.out = length(A))
  sorted_A <- sort(A)
  
  B_transformed <- approx(x = probs,
                          y = sorted_A,
                          xout = rank(B)/(length(B) + 1),
                          method = "linear")$y
  return(B_transformed)
}

nbg_dwd_dat_summer = fread("data/era5/nbg_dwd_dat_summer.csv")
nbg_tasmax_era5_extract = fread("data/era5/nbg_tasmax_era5_extract.csv")

nbg_tasmax_summer = nbg_dwd_dat_summer[
  nbg_tasmax_era5_extract[, c("date", "tasmax_era5_C")]
  , on = "date"
][
  , tmax_diff := air_temp_max - tasmax_era5_C
]

nbg_tasmax_summer[
  , tmax_qmapped := moment_match(tmax_diff, tasmax_era5_C)
]

# test split
for (i in unique(nbg_tasmax_summer$decade)) {
  dcd = i
  train = nbg_tasmax_summer[!decade == dcd, ]
  test = nbg_tasmax_summer[decade == dcd, ]
  
  # quantile_match(train$air_temp_max, test$tasmax_era5_C)
  
  test[
    , test_mapped := moment_match(train$tmax_diff, test$tasmax_era5_C) + tasmax_era5_C
    # , test_mapped := quantile_match(train$air_temp_max, test$tasmax_era5_C)
  ]
  
  plot_df = melt(
    test
    , id.vars = "date"
    , measure.vars = c("air_temp_max", "tasmax_era5_C", "test_mapped")
    # , measure.vars = c("tmax_diff", "test_mapped")
  )
  
  plt = ggplot(
    plot_df
    , aes(
      x = value
      , fill = variable
    )
  ) +
    geom_density(
      alpha = 0.5
    ) +
    theme_minimal() +
    labs(title = dcd)
  
  print(plt)
  
}


