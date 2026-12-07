library(stars)
library(sf)
library(mapview)
library(data.table)

round_any = function(x, accuracy, f = round){
  f(x / accuracy) * accuracy
}

era5_tasmax = read_stars(
  "data/era5/ERA5_tasmax_day_1961-2025_JJA_regridded_1p0deg.nc"
) |> 
  st_set_crs("EPSG:4326")

era5_tasmax_date_units = units(
  st_dimensions(era5_tasmax)$valid_time$values$start
)

origin = sub(
  "[a-zA-Z ]*"
  , ""
  , era5_tasmax_date_units$numerator
)

era5_tasmax_dates = as.Date(
  st_dimensions(era5_tasmax)$valid_time$values$start
  , origin = origin
)


## get station location dwd nürnberg
dwd_nbg_geoinfo = read.csv2(
  "data/dwd/DWD_Nürnberg_Wetterstation/tageswerte_KL_03668_akt/Metadaten_Geographie_03668.txt"
)

dwd_nbg_geoinfo$Stationsname = "Nuernberg"
dwd_nbg_geoinfo$von_datum = as.Date(
  strptime(
    dwd_nbg_geoinfo$von_datum
    , format = "%Y%m%d"
  )
)
dwd_nbg_geoinfo$bis_datum = as.Date(
  strptime(
    dwd_nbg_geoinfo$bis_datum
    , format = "%Y%m%d"
  )
)

sbs = dwd_nbg_geoinfo$von_datum >= era5_tasmax_dates[1] | 
  dwd_nbg_geoinfo$bis_datum >= era5_tasmax_dates[1]

dwd_nbg_geoinfo = dwd_nbg_geoinfo[sbs, ]

dwd_nbg_geoinfo_sf = st_as_sf(
  dwd_nbg_geoinfo
  , coords = c("Geogr.Laenge", "Geogr.Breite")
  , crs = 4326
)

## check if all dwd location within one cell of ERA5 grid
mapview(
  st_geometry(st_xy2sfc(era5_tasmax, as_points = FALSE))
) +
  mapview(
    dwd_nbg_geoinfo_sf
    , col.regions = "red"
  )

## all in one cell, so we simply take the latest location
tasmax_nbg = as.data.frame(
  st_extract(
    era5_tasmax
    , st_geometry(
      dwd_nbg_geoinfo_sf[nrow(dwd_nbg_geoinfo_sf), ]
    )
  )
)

tasmax_nbg$date = as.Date(tasmax_nbg$valid_time, origin = "1961-06-01")
nbg_tasmax_era5_extract = tasmax_nbg[, c(4, 3)]
names(nbg_tasmax_era5_extract) = c("date", "tasmax_era5")


nbg_tasmax_era5_extract = as.data.table(nbg_tasmax_era5_extract)

nbg_tasmax_era5_extract[
  , ":="(
    "year" = substr(date, 1, 4)
    , "month" = substr(date, 6, 7)
    , "day" = substr(date, 9, 10)
  )
]
nbg_tasmax_era5_extract[
  , "decade" := as.character(round_any(as.numeric(year), 10))
]

nbg_tasmax_era5_extract = v[as.numeric(year) < 2026, ]
nbg_tasmax_era5_extract[
  , tasmax := units::ud_convert(tasmax_era5, "degK", "degC")
]

write.csv(
  nbg_tasmax_era5_extract
  , file = "data/era5/nbg_tasmax_era5_extract.csv"
  , row.names = FALSE
)



library(ggplot2)
library(ggridges)


ggplot(
  nbg_tasmax_era5_extract
  , aes(
    x = tasmax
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
