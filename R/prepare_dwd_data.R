library(data.table)

# taken from https://www.r-bloggers.com/2023/04/rounding-in-r-common-data-wrangling-frustrations-and-workarounds-in-r-julia-and-python/
true_round <- function(number, digits = 0) {
  posneg <- sign(number)
  number <- abs(number) * 10^digits
  number <- number + 0.5 + sqrt(.Machine$double.eps)
  number <- trunc(number)
  number <- number / 10 ^ digits
  number * posneg
}

round_any = function(x, accuracy, f = true_round){
  f(x / accuracy) * accuracy
}

fls = list.files(
  "data/dwd/DWD_Nürnberg_Wetterstation"
  , pattern = ".txt$"
  , full.names = TRUE
)

metdat = lapply(
  fls
  , fread
  , sep = ";"
)

# identical(names(metdat[[1]]), names(metdat[[2]]))
# plot(density(metdat[[1]]$TMK))

names_map = list(
  "STATIONS_ID" = "station_id"
  , "MESS_DATUM" = "date"
  , "QN_3" = "qn_3"
  , "FX" = "gust"
  , "FM" = "ws"
  , "QN_4" = "qn_4"
  , "RSK" = "precip_sum"
  , "RSKF" = "precip_type"
  , "SDK" = "sunshine_hours_sum"
  , "SHK_TAG" = "snow_height"
  , "NM" = "cloud_amount_mean"
  , "VPM" = "vapor_pressure_mean"
  , "PM" = "atmos_pressure_mean"
  , "TMK" = "air_temp_mean"
  , "UPM" = "rel_hum_mean"
  , "TXK" = "air_temp_max"
  , "TNK" = "air_temp_min"
  , "TGK" = "ground_temp_min"
  , "eor" = "eor"
)

metdat = lapply(
  metdat
  , \(dat) {
    names(dat) = unlist(unname(names_map[names(dat)]))
    return(dat)
  }
)

nbg_dwd_dat = Reduce(funion, metdat)

nbg_dwd_dat[, 
            ":="("year" = substr(date, 1, 4)
                 , "month" = substr(date, 5, 6)
                 , "day" = substr(date, 7, 8))
            ]
nbg_dwd_dat[,
            "decade" := as.character(round_any(as.numeric(year), 10))
]

nbg_dwd_dat[
  , date := as.Date(
    strptime(date, format = "%Y%m%d")
  )
]

nbg_dwd_dat = nbg_dwd_dat[as.numeric(year) < 2026, ]

nbg_dwd_dat_summer = nbg_dwd_dat[
  as.numeric(month) %in% c(6, 7, 8)
  ][
  , ":="("mean_max_decade" = mean(air_temp_max, na.rm = TRUE)
         , "max_max_decade" = max(air_temp_max, na.rm = TRUE)
  )
  , by = "decade"
  ]

write.csv(
  nbg_dwd_dat_summer
  , file = "data/era5/nbg_dwd_dat_summer.csv"
  , row.names = FALSE
)


## some plotting

# for (i in 1955:2025) {
#   nbg_dwd_dat[
#     as.numeric(year) == i & 
#       as.numeric(month) %in% c(6, 7, 8)
#     , {
#       plot(
#         density(air_temp_max)
#         , xlim = c(5, 45)
#         , ylim = c(0, 0.15)
#       )
#       text(x = 40, y = 0.125, i) 
#     }
#   ]
# }


library(ggplot2)
library(ggridges)


ggplot(
  nbg_dwd_dat_summer
  , aes(
    x = air_temp_max
    , y = as.factor(decade)
    , fill = stat(x)
  )
) +
  geom_density_ridges_gradient(
    rel_min_height = 0.01
    , scale = 4
    , linewidth = 0.25
  ) +
  scale_x_continuous(expand = c(0, 0)) +
  theme_ridges() + 
  # scale_fill_viridis_c(option = "turbo") +
  # theme(legend.position = "none") + 
  scale_fill_viridis_c(name = "Temp. [°C]", option = "B") +
  ylab("Decade") +
  xlab("Daily Maximum Temperature JJA")

# nbg_dwd_dat_summer[
#   , plot(density(air_temp_max))
# ]

