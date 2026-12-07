library(ncdf4)
library(tictoc)
library(kohonen)
library(DescTools)
library(Rcpp)
library(fields)

fls_cmip_historic = list.files(
  "data/psl/historical"
  , full.names = TRUE
  , recursive = FALSE
)

nc_slp = nc_open(fls_cmip_historic[15])

# get variables
slp = ncvar_get(nc_slp, varid = "psl")
lat = ncvar_get(nc_slp, varid = "lat")
lon = ncvar_get(nc_slp, varid = "lon")
time = ncvar_get(nc_slp, varid = "time")

slp = slp / 100
slp_mean = mean(slp, na.rm = T)
slp_anom = slp - slp_mean

image(lon, lat, slp[, , 1000])
contour(x = lon, y = lat, z = slp[, , 1000], col = "white", lty = 3, add = TRUE)
world(add = TRUE)

slp_anom_z = (slp_anom - mean(slp_anom)) / sd(slp_anom)
# slp_anom_z = scale(slp_anom)

deg2rad = function(deg) {
  (deg * pi) / (180)
}

lat_rad_cos_sqrt = sqrt(cos(deg2rad(lat)))
cor_factor = matrix(
  lat_rad_cos_sqrt
  ,nrow = length(lon)
  ,ncol = length(lat)
  , byrow = T
)

slp_anom_z_aw = array(
  NA
  , c(
    dim(slp_anom_z)[1]
    ,dim(slp_anom_z)[2]
    ,dim(slp_anom_z)[3]
  )
)

for (i in 1:(dim(slp_anom_z)[3])) {
  slp_anom_z_aw[, , i] = slp_anom_z[, , i] * cor_factor
}

jnk = do.call(
  rbind
  , lapply(
    seq(dim(slp_anom_z_aw)[3])
    , \(i) {
      as.vector(t(slp_anom_z_aw[, , i]))
    }
  )
)

output = som(jnk, grid = somgrid(4, 3, "hexagonal"))

for (i in sort(unique(output$unit.classif))) {
  idx = which(output$unit.classif == i)
  
  jnk_sbs = jnk[idx, ]
  
  jnk_mn = colMeans(jnk_sbs)
  
  out_mean = matrix(jnk_mn, nrow = nrow(slp[, , 1]), ncol = ncol(slp[, , 1]), byrow = TRUE)
  
  image(lon, lat, out_mean, main = i)
  contour(x = lon, y = lat, z = out_mean, col = "white", lty = 3, add = TRUE)
  world(add = TRUE)
}

