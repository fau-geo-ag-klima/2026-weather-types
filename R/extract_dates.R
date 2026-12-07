library(terra)
library(remote)
library(ncdf4)
library(ncdfCF)
library(CFtime)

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
  
  time_var = ifelse(i == 1, "valid_time", "time")
  
  nc_slp_hist = ncdfCF::open_ncdf(fls[[i]][1])
  
  tm = nc_slp_hist[[time_var]]
  
  date_hist = as_timestamp(
    CFtime(
      definition = tm$attribute("units")
      , calendar = tm$attribute("calendar")
      , offsets = tm$values
    )
    , format = "date"
  )

  cat(
    sprintf(
      "\ndate range %s: %s - %s"
      , nm
      , range(date_hist)[1]
      , range(date_hist)[2]
    )
  )

  DF = data.frame(
    model = nm
    , scenario = "historic"
    , date = date_hist
  )

  if (i > 1) {
    nc_slp_ssp245 = ncdfCF::open_ncdf(fls[[i]][2])
    
    tm = nc_slp_ssp245[[time_var]]
    
    date_ssp245 = as_timestamp(
      CFtime(
        definition = tm$attribute("units")
        , calendar = tm$attribute("calendar")
        , offsets = tm$values
      )
      , format = "date"
    )
    
    cat(
      sprintf(
        "\ndate range %s: %s - %s"
        , nm
        , range(date_ssp245)[1]
        , range(date_ssp245)[2]
      )
    )
    
    DF_ssp245 = data.frame(
      model = nm
      , scenario = "ssp245"
      , date = date_ssp245
    )
    
    DF = rbind(DF, DF_ssp245)
  }
  
  cat(
    sprintf(
      "\n number of rows in time DF: %s"
      , nrow(DF)
    )
  )
  
  write.csv(
    DF
    , file = sprintf(
      "data/dates/%s_dates.csv"
      , nm
    )
    , row.names = FALSE
  )

}
  
  