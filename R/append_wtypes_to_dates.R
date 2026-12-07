source("R/helper_functions.R")

## create historic and future file list ========================================
date_fls = list.files("data/dates", full.names = TRUE)

meta_table = read.csv("data/som_meta/som_metadata.csv")
som_mat = readRDS("data/som/master_som_output.rds")

for (i in seq(meta_table$dataset)) {
  
  gcm = meta_table$dataset[i]
  
  cat(
    sprintf(
      "\n processing GCM %s - [%s of %s]"
      , gcm
      , i
      , length(meta_table$dataset)
    )
  )
  
  gcm_idx = grep(gcm, date_fls)
  
  classes = extractSOMClasses(gcm, "all", meta_table, som_mat)
  
  dates = read.csv(
    sprintf(
      "data/dates/%s_dates.csv"
      , gcm
    )
  )
  
  stopifnot(
    "class length and date length don't match" = length(classes) == nrow(dates)
  )
  
  dates$wtype = classes
  
  write.csv(
    dates
    , sprintf(
      "data/types/%s_types.csv"
      , gcm
    )
    , row.names = FALSE
  )
  
}
