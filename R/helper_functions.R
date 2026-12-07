extractSOMClasses = function(
    name = "ERA5"
    , what = c("historic", "ssp245", "all")
    , meta_table = "data/som_meta/som_metadata.csv"
    , som_mat = "data/som/master_som_output.rds"
) {
  if (!is.data.frame(meta_table)) {
    cat(
      sprintf(
        "\nreading meta_table from file %s"
        , meta_table
      )
    )
    meta_table = read.csv(meta_table)
  }
  
  if (!inherits(som_mat, "kohonen")) {
    cat(
      sprintf(
        "\nreading som_mat from file %s"
        , som_mat
      )
    )
    som_mat = readRDS(som_mat)
  }
  
  ind = which(meta_table$dataset == name)
  
  name_meta = meta_table[ind, ]
  
  strtnd = extractStartEnd(name_meta, what)
  
  return(som_mat$unit.classif[strtnd["start"]:strtnd["end"]])
  
}

extractStartEnd = function(
    meta
    , what = c("historic", "ssp245", "all")
) {
  
  stopifnot(
    "meta must be provided" = !missing(meta)
  )
  
  what = match.arg(what)
  
  if (what == "historic") {
    return(c("start" = meta$start_hist, "end" = meta$end_hist))
  }
  
  if (what == "ssp245") {
    return(c("start" = meta$start_ssp245, "end" = meta$end_ssp245))
  }
  
  if (what == "all") {
    
    return(
      c(
        "start" = meta$start_hist
        , "end" = meta$end_hist + meta$size_ssp245
      )
    )
  }
  
}

extractMeanPressureField = function(
    name = "ERA5"
    , what = c("historic", "ssp245", "all")
    , type = 1
) {
  
  what = match.arg(what)
  
  fls_hist = grep(
    name
    , list.files("data/psl/historical", full.names = TRUE)
    , value = TRUE
  )
  
  fls_ssp245 = grep(
    name
    , list.files("data/psl/ssp245", full.names = TRUE)
    , value = TRUE
  )
  
  fls = switch(
    what
    , "historic" = fls_hist
    , "ssp245" = fls_ssp245
    , "all" = c(fls_hist, fls_ssp245)
  )
  
  pfields = terra::rast(fls)
  
  type_fl = grep(
    name
    , list.files("data/types", full.names = TRUE)
    , value = TRUE
  )
  
  types = read.csv(type_fl)
  
  idx = which(types$wtype == type)
  
  mean_pfield = terra::mean(pfields[[idx]])
  
  return(mean_pfield)
  
}

extractMeanPressureFieldSOM = function(
    what = c("historic", "ssp245", "all")
    , type = 1
    , som_mat = "data/som/master_som_output.rds"
    , master_stack = NULL
) {
  
  what = match.arg(what)
  
  ## master SOM
  if (!inherits(som_mat, "kohonen")) {
    cat(
      sprintf(
        "\nreading som_mat from file %s"
        , som_mat
      )
    )
    som_mat = readRDS(som_mat)
  }
  
  if (is.null(master_stack)) {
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
    
    fls = unlist(c(list(fls_era5_historic), fls_cmip))
    
    master_stack = terra::rast(fls)
    
  }
  
  types = som_mat$unit.classif
  
  idx = which(types == type)
  
  mean_pfield = terra::mean(master_stack[[idx]])
  
  return(mean_pfield)
  
}


plotMeanPressureField = function(
    name = "ERA5"
    , what = c("historic", "ssp245", "all")
    , type = 1
    , smooth = TRUE
) {
  
  field = extractMeanPressureField(
    name = name
    , what = what
    , type = type
  )
  
  if (smooth) {
    field = terra::focal(field, fun = "mean", expand = TRUE)
  }
  
  stopifnot(
    "need package tidyterra" = requireNamespace("tidyterra", quietly = TRUE)
  )
  
  stopifnot(
    "need package ggplot2" = requireNamespace("ggplot2", quietly = TRUE)
  )
  
  title = sprintf(
    "Model: %s | Type: %s"
    , name
    , type
  )
  
  extent = terra::ext(field)
  world = terra::as.lines(terra::vect(tmap::World))
  europe = terra::crop(world, extent)
  
  thm = theme_minimal()
  thm$margins = ggplot2::margin_auto()
  thm$spacing = ggplot2::unit(0, "pt")
  
  ggplot2::ggplot() +
    # tidyterra::geom_spatraster(data = field) +
    tidyterra::geom_spatraster_contour_filled(
      data = field
    ) +
    tidyterra::geom_spatvector(
      data = europe
      , linewidth = 0.4
      , colour = "grey30"
    ) +
    tidyterra::geom_spatraster_contour_text(
      data = field
      , label_placer = isoband::label_placer_none()
      , breaks = seq(98000, 103000, 50)
      , linewidth = 0.2
      , linetype = 3
      , colour = "#ffffff"
    ) +
    tidyterra::geom_spatraster_contour_text(
      data = field
      , label_placer = isoband::label_placer_minmax()
      , breaks = seq(98000, 103000, 200)
      , linewidth = 0.4
      , linetype = 1
      , colour = "#ffffff"
      , size = 3
    ) +
    # ggplot2::scale_fill_continuous(palette = "Blue-Red") +
    ggplot2::scale_fill_discrete(palette = "Blue-Red") +
    ggtitle(title) +
    theme_void() #thm
  
  # terra::plot(field, main = title)
  # terra::contour(field, add = TRUE, col = "white")
  # fields::world(add = TRUE)
  
}
