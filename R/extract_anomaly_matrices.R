library(terra)
library(remote)

## create historic and future file list ========================================
fls_historic = list.files(
  "data/psl/historical"
  , full.names = TRUE
  , recursive = FALSE
)

fls_era5_historic = fls_historic[1]
fls_cmip_historic = fls_historic[-1]

fls_cmip_ssp245 = list.files(
  "data/psl/ssp245"
  , full.names = TRUE
  , recursive = FALSE
)

fls_cmip = lapply(
  seq(fls_cmip_historic)
  , \(i) {
    c(fls_cmip_historic[i], fls_cmip_ssp245[i])
  }
)

fls = c(list(fls_era5_historic), fls_cmip)

## calculate geographically weighted, z-transformed square root anomalies
## see https://journals.ametsoc.org/view/journals/clim/21/23/2008jcli2380.1.xml
## (Fußnote 1) for explanation of square root transform
for (i in seq(length(fls))) {
  
  nm = gsub(
    "_historical_JJA_30N70N_50W40E_regridded_1p0deg.nc|_day_1961-2026_JJA_regridded_1p0deg.nc"
    , ""
    , basename(fls[[i]][1])
  )
  
  nm = gsub("_psl|psl_", "", nm)
  
  cat(
    sprintf(
      "\n processing GCM %s - [%s of %s]"
      , nm
      , i
      , length(fls)
    )
  )
  
  stck = rast(fls[[i]])
  # stck = rast(c(fls_cmip_historic, fls_cmip_ssp245))
  
  layer_mat = t(values(stck))
  wgts = rep(getWeights(stck), nrow(layer_mat))
  
  wmn = weighted.mean(layer_mat, w = wgts)
  
  res = abs(layer_mat - wmn)
  wsd = weighted.mean(res, w = wgts)
  
  orig_vals = values(stck)
  
  ## z-transform with geographically weighted mean and sd and multiply by square
  ## root of geogrpahic weights
  values(stck) = ((orig_vals - wmn) / wsd) * sqrt(wgts)

  mat = t(values(stck))
  
  saveRDS(
    mat
    , file.path("data/som_mats/", nm, ".rds", fsep = "")
  )
  
}
