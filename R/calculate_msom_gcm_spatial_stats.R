library(terra)
library(dplyr)

fls = list.files(
  "data/mean_type_psl_fields"
  , full.names = TRUE
)

# master som
idx_msom = grep("MSOM", fls)
idx_era5 = grep("ERA5", fls)

fl_msom = fls[idx_msom]
fl_era5 = fls[idx_era5]
fls_gcms = fls[-idx_msom]

msom_fields = terra::unwrap(readRDS(fl_msom))
era5_fields = terra::unwrap(readRDS(fl_era5))

# loop over individual gcms
meta_table = read.csv("data/som_meta/som_metadata.csv")

cor_tab_msom = do.call(
  rbind
  , lapply(
    seq(length(meta_table$dataset))
    , \(i) {
      
      gcm_name = gsub(
        "mean_psl_fields_"
        , ""
        , basename(
          tools::file_path_sans_ext(
            fls_gcms[i]
          )
        )
      )
      
      cat(
        sprintf(
          "\ngenerating %s psl field comparisons [%s of %s]"
          , gcm_name
          , i
          , length(meta_table$dataset)
        )
      )
      
      fields = terra::unwrap(readRDS(fls_gcms[i]))
      
      do.call(
        rbind
        , lapply(
          1:12
          , \(j) {
            
            cat(
              sprintf(
                "\ngenerating %s psl field comparisons for type %s [of %s]"
                , gcm_name
                , j
                , 12
              )
            )
            
            msom_field = msom_fields[[j]]
            msom_mat = as.matrix(msom_field, wide = TRUE)
            gcm_field = fields[[j]]
            gcm_mat = as.matrix(gcm_field, wide = TRUE)
            
            ssim = SSIMmap::ssim_raster(
              msom_field
              , gcm_field
              , global = TRUE
              , w = 2
            )
            ssimmean = ssim$summary$mean[1]
            rv = MatrixCorrelation::RV(msom_mat, gcm_mat, center = FALSE)
            s1 = SpatialVx::S1(msom_mat, xhat = gcm_mat)
            
            data.frame(
              master = "Master-SOM"
              , target = gcm_name
              , wtype = sprintf("WT_%02d", j)
              , ssim = ssimmean
              , rv = rv
              , s1 = s1
              , total = ssimmean * rv * (1 - s1)
            )
            
          }
        )
      )
      
    }
  )
)

write.csv(
  cor_tab_msom
  , "data/type_spatial_stats/all/spatial_stats_all.csv"
  , row.names = FALSE
)


## ERA5 as master
cor_tab_era5 = do.call(
  rbind
  , lapply(
    seq(length(meta_table$dataset))
    , \(i) {
      
      gcm_name = gsub(
        "mean_psl_fields_"
        , ""
        , basename(
          tools::file_path_sans_ext(
            fls_gcms[i]
          )
        )
      )
      
      cat(
        sprintf(
          "\ngenerating %s psl field comparisons [%s of %s]"
          , gcm_name
          , i
          , length(meta_table$dataset)
        )
      )
      
      fields = terra::unwrap(readRDS(fls_gcms[i]))
      
      do.call(
        rbind
        , lapply(
          1:12
          , \(j) {
            
            cat(
              sprintf(
                "\ngenerating %s psl field comparisons for type %s [of %s]"
                , gcm_name
                , j
                , 12
              )
            )
            
            era5_field = era5_fields[[j]]
            era5_mat = as.matrix(era5_field, wide = TRUE)
            gcm_field = fields[[j]]
            gcm_mat = as.matrix(gcm_field, wide = TRUE)
            
            ssim = SSIMmap::ssim_raster(
              era5_field
              , gcm_field
              , global = TRUE
              , w = 2
            )
            ssimmean = ssim$summary$mean[1]
            rv = MatrixCorrelation::RV(era5_mat, gcm_mat, center = FALSE)
            s1 = SpatialVx::S1(era5_mat, xhat = gcm_mat)
            
            data.frame(
              master = "ERA5-SOM"
              , target = gcm_name
              , wtype = sprintf("WT_%02d", j)
              , ssim = ssimmean
              , rv = rv
              , s1 = s1
              , total = ssimmean * rv * (1 - s1)
            )
            
          }
        )
      )
      
    }
  )
)

write.csv(
  cor_tab_era5
  , "data/type_spatial_stats/historic/spatial_stats_historic.csv"
  , row.names = FALSE
)

