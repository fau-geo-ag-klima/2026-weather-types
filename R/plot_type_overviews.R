## setup
source("R/helper_functions.R")


## master SOM
# master_som = readRDS("data/som/master_som_output.rds")
# master_stck = terra::rast(unlist(fls))
# 
# # jnk = extractMeanPressureFieldSOM("all", 1, master_som, master_stck)
# 
# field_lst = lapply(
#   1:12
#   , \(i) {
#     extractMeanPressureFieldSOM(
#       "all"
#       , i
#       , master_som
#       , master_stck
#     )
#   }
# )

png_file = "figures/type_overviews/Master_SOM.png"

# fields = do.call(c, field_lst) / 100
# names(fields) = sprintf("Weather Type %s", 1:12)

fields = readRDS(
  "data/mean_type_psl_fields/mean_psl_fields_MSOM.rds"
)

fields = terra::focal(fields, fun = "mean", expand = TRUE)

extent = terra::ext(fields)
world = terra::as.lines(terra::vect(tmap::World))
europe = terra::crop(world, extent)

p_min = 990
p_max = 1040
step_size = 4
major_breaks = seq(p_min, p_max, step_size)
minor_breaks = seq(p_min, p_max, step_size / 2)

plt = ggplot2::ggplot() +
  tidyterra::geom_spatraster_contour_filled(
    data = fields
    , breaks = major_breaks
  ) +
  facet_wrap(~lyr, nrow = 3) +
  tidyterra::geom_spatvector(
    data = europe
    , linewidth = 0.2
    , colour = "grey60"
  ) +
  tidyterra::geom_spatraster_contour_text(
    data = fields
    , label_placer = isoband::label_placer_none()
    , breaks = minor_breaks
    , linewidth = 0.1
    , linetype = 3
    , colour = "#ffffff"
  ) +
  tidyterra::geom_spatraster_contour_text(
    data = fields
    , label_placer = isoband::label_placer_minmax()
    , breaks = major_breaks
    , linewidth = 0.2
    , linetype = 1
    , colour = "#ffffff"
    , size = 2
  ) +
  # ggplot2::scale_fill_continuous(palette = "Blue-Red") +
  ggplot2::scale_fill_discrete(
    palette = "Berlin"
    , breaks = major_breaks
    , drop = FALSE
    # , limits = as.factor(major_breaks)
    , guide="none"
  ) +
  ggtitle("Master SOM") +
  theme_minimal()


## plot overviews
png(filename = png_file, width = 30, height = 20, units = "cm", res = 300)
print(plt)
dev.off()







## models individually
meta_table = read.csv("data/som_meta/som_metadata.csv")

for (i in seq(length(meta_table$dataset))) {
  
  model = meta_table$dataset[i]
  
  cat(
    sprintf(
      "\nplotting %s types overview [%s of %s]"
      , model
      , i
      , length(meta_table$dataset)
    )
  )
  
  png_file = file.path(
    "figures/type_overviews"
    , sprintf(
      "%s_overview.png"
      , model
    )
  )
  
  # ## extract and crop relevant data
  # field_lst = lapply(
  #   1:12
  #   , \(i) {
  #     extractMeanPressureField(
  #       model
  #       , "all"
  #       , i
  #     )
  #   }
  # )
  # 
  # fields = do.call(c, field_lst) / 100
  # names(fields) = sprintf("Weather Type %s", 1:12)
  
  fls = list.files(
    "data/mean_type_psl_fields"
    , full.names = TRUE
  )
  
  model_idx = grep(model, fls)
  
  fields = readRDS(
    fls[model_idx]
  )
  
  fields = terra::focal(fields, fun = "mean", expand = TRUE)
  
  extent = terra::ext(fields)
  world = terra::as.lines(terra::vect(tmap::World))
  europe = terra::crop(world, extent)
  
  p_min = 990
  p_max = 1040
  step_size = 4
  major_breaks = seq(p_min, p_max, step_size)
  minor_breaks = seq(p_min, p_max, step_size / 2)
  
  plt = ggplot() +
    tidyterra::geom_spatraster_contour_filled(
      data = fields
      , breaks = major_breaks
    ) +
    facet_wrap(~lyr, nrow = 3) +
    tidyterra::geom_spatvector(
      data = europe
      , linewidth = 0.2
      , colour = "grey60"
    ) +
    tidyterra::geom_spatraster_contour_text(
      data = fields
      , label_placer = isoband::label_placer_none()
      , breaks = minor_breaks
      , linewidth = 0.1
      , linetype = 3
      , colour = "#ffffff"
    ) +
    tidyterra::geom_spatraster_contour_text(
      data = fields
      , label_placer = isoband::label_placer_minmax()
      , breaks = major_breaks
      , linewidth = 0.2
      , linetype = 1
      , colour = "#ffffff"
      , size = 2
    ) +
    # ggplot2::scale_fill_continuous(palette = "Blue-Red") +
    ggplot2::scale_fill_discrete(
      palette = "Berlin"
      , breaks = major_breaks
      , drop = FALSE
      # , limits = as.factor(major_breaks)
      , guide="none"
    ) +
    ggtitle(model) +
    theme_minimal()
  
  
  ## plot overviews
  png(filename = png_file, width = 30, height = 20, units = "cm", res = 300)
  print(plt)
  dev.off()
  
}
