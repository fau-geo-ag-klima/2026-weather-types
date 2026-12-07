library(terra)
library(remote)

## 1st is ERA - treat individually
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

strt = 1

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
  
  
  stck = rast(fls[[i]][1])
  size_hist = nlyr(stck)
  size_ssp245 = 0
  
  strt_hist = strt
  nd_hist = strt_hist + size_hist - 1
  strt_ssp245 = 0
  nd_ssp245 = 0
  
  if (i > 1) {
    stck_ssp245 = rast(fls[[i]][2])
    size_ssp245 = nlyr(stck_ssp245)
    strt_ssp245 = nd_hist + 1
    nd_ssp245 = strt_ssp245 + size_ssp245 - 1
    stck = c(stck, stck_ssp245)
  }
  
  layer_mat = t(values(stck))
  wgts = rep(getWeights(stck), nrow(layer_mat))
  
  wmn = weighted.mean(layer_mat, w = wgts)
  
  res = abs(layer_mat - wmn)
  wsd = weighted.mean(res, w = wgts)
  
  meta = data.frame(
    dataset = nm
    , size_hist = size_hist
    , start_hist = strt_hist
    , end_hist = nd_hist
    , size_ssp245 = size_ssp245
    , start_ssp245 = strt_ssp245
    , end_ssp245 = nd_ssp245
    , weighted_mean = wmn
    , weighted_sd = wsd
  )
  
  write.table(
    meta
    , file = "data/som_meta/som_metadata.csv"
    , append = TRUE
    , sep = ","
    , row.names = FALSE
    , col.names = ifelse(i == 1, TRUE, FALSE)
  )
  
  strt = ifelse(i == 1, nd_hist + 1, nd_ssp245 + 1)
  
}


# 
# 
# ## FIXME: need to write mat to disk and append all other CMIPs
# 
# ## This will need to be run later, when we have the big anim_z_aw matrix!
# output = som(mat, grid = somgrid(4, 3, "rectangular"))
# 
# for (i in sort(unique(output$unit.classif))) {
#   idx = which(output$unit.classif == i)
#   rst = mean(subset(stck, idx))
#   plot(rst, main = i)
#   contour(rst, add = TRUE, col = "white")
#   world(add = TRUE)
# }
# 
# hist(output$unit.classif)
