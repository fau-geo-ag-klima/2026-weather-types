library(terra)
library(dplyr)

fls = list.files(
  "data/mean_type_psl_fields"
  , full.names = TRUE
)

# master som
idx_msom = grep("MSOM", fls)

fl_msom = fls[idx_msom]
fls_gcms = fls[-idx_msom]

msom_fields = terra::unwrap(readRDS(fl_msom))

# loop over individual gcms
meta_table = read.csv("data/som_meta/som_metadata.csv")

cor_tab = do.call(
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
  cor_tab
  , "data/type_spatial_stats/all/spatial_stats_all.csv"
  , row.names = FALSE
)

cor_tab |> 
  group_by(dataset) |> 
  summarise(
    "mean" = mean(total)
    , "sd" = sd(total)
  ) |>
  arrange(desc(mean))
