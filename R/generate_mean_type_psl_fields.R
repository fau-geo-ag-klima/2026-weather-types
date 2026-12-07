library(terra)

## setup
source("R/helper_functions.R")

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

## master SOM
master_som = readRDS("data/som/master_som_output.rds")
master_stck = terra::rast(unlist(fls))

# jnk = extractMeanPressureFieldSOM("all", 1, master_som, master_stck)

field_lst = lapply(
  1:12
  , \(i) {
    extractMeanPressureFieldSOM(
      "all"
      , i
      , master_som
      , master_stck
    )
  }
)

fields = do.call(c, field_lst) / 100
names(fields) = sprintf("WT_%02d", 1:12)

saveRDS(
  fields
  , file = "data/mean_type_psl_fields/mean_psl_fields_MSOM.rds"
)


## models individually
meta_table = read.csv("data/som_meta/som_metadata.csv")

for (i in seq(length(meta_table$dataset))) {
  
  model = meta_table$dataset[i]
  
  cat(
    sprintf(
      "\ngenerating %s mean type psl fields [%s of %s]"
      , model
      , i
      , length(meta_table$dataset)
    )
  )
  
  rds_file = file.path(
    "data/mean_type_psl_fields"
    , sprintf(
      "mean_psl_fields_%s.rds"
      , model
    )
  )
  
  ## extract and crop relevant data
  field_lst = lapply(
    1:12
    , \(j) {
      extractMeanPressureField(
        model
        , "all"
        , j
      )
    }
  )
  
  fields = do.call(c, field_lst) / 100
  names(fields) = sprintf("WT_%02d", 1:12)
  
  saveRDS(
    fields
    , file = rds_file
  )
  
}
