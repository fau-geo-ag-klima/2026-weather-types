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

extent = terra::ext(msom_fields)
world = terra::as.lines(terra::vect(tmap::World))
europe = terra::crop(world, extent)

p_min = 990
p_max = 1040
step_size = 4
major_breaks = seq(p_min, p_max, step_size)
minor_breaks = seq(p_min, p_max, step_size / 2)

diff_lims = c(-10, 10)


for (i in seq(length(meta_table$dataset))) {
  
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
  
  for (j in 1:12) {
    
    cat(
      sprintf(
        "\ngenerating %s psl field comparisons for type %s [of %s]"
        , gcm_name
        , j
        , 12
      )
    )
    
    msom_field = msom_fields[[j]]
    gcm_field = fields[[j]]
    diff_field = gcm_field - msom_field
    
    stck = terra::rast(list(msom_field, gcm_field, diff_field))
    names(stck) = c("MSOM", gcm_name, sprintf("%s - MSOM", gcm_name))
    
    plt_fields = ggplot2::ggplot() +
      tidyterra::geom_spatraster_contour_filled(
        data = stck[[1:2]]
        , maxcell = Inf
        , breaks = major_breaks
      ) +
      facet_wrap(~lyr, ncol = 2) + 
      tidyterra::geom_spatvector(
        data = europe
        , linewidth = 0.2
        , colour = "grey60"
      ) +
      tidyterra::geom_spatraster_contour_text(
        data = stck[[1:2]]
        , label_placer = isoband::label_placer_none()
        , breaks = minor_breaks
        , linewidth = 0.1
        , linetype = 3
        , colour = "#ffffff"
      ) +
      tidyterra::geom_spatraster_contour_text(
        data = stck[[1:2]]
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
      ggtitle(
        sprintf(
          "%s [ %s ]"
          , gcm_name
          , sprintf("WT_%02d", j)
        )
      ) +
      theme_minimal()
    
    plt_diff = ggplot2::ggplot() +
      tidyterra::geom_spatraster(
        data = stck[[3]]
      ) + 
      scale_fill_gradientn(
        colours  = grDevices::hcl.colors(11, "Blue-Red")
        , limits = diff_lims
        , rescaler = ~ scales::rescale_mid(
          .x
          , from = diff_lims
          , mid = 0)   # neutral colour at 0
      ) +
      tidyterra::geom_spatraster_contour_text(
        data = stck[[3]]
        , label_placer = isoband::label_placer_minmax()
        , breaks = diff_lims[1]:diff_lims[2]
        , linewidth = 0.2
        , linetype = 1
        , colour = "#000000"
      ) +
      ggtitle(sprintf("%s - MSOM [ %s ]", gcm_name, sprintf("WT_%02d", j))) +
      theme_minimal()
      
    plt = patchwork::wrap_plots(
      list(
        plt_fields
        , plt_diff
      )
      , ncol = 2
    ) +
      patchwork::plot_layout(widths = c(2, 1))
    
    png_file = file.path(
      "figures/type_comparisons"
      , sprintf(
        "%s_type_%s_comparison.png"
        , gcm_name
        , sprintf("%02d", j)
      )
    )
    
    png(filename = png_file, width = 30, height = 10, units = "cm", res = 150)
    print(plt)
    dev.off()
    
  }
  
}
