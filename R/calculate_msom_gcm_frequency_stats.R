compare_freqs <- function(f1, f2, ordered = FALSE) {
  p <- f1 / sum(f1); q <- f2 / sum(f2)
  m <- (p + q) / 2
  kl <- function(a, b) sum(ifelse(a > 0, a * log2(a / b), 0))
  out <- data.frame(
    hellinger = sqrt(sum((sqrt(p) - sqrt(q))^2) / 2), # hellinger distance
    jsd       = (kl(p, m) + kl(q, m)) / 2,            # jensen-shannon divergence
    overlap   = sum(pmin(p, q))                       # overlap
  )
  
  out
}


calculateSOMCorrelation = function(
    master_freqs
    , master = "Master-SOM"
    # , target_freqs
    , models
    , type_files = list.files("data/types", full.names = TRUE)
    , scenario = c("historic", "ssp245", "all")
    , plot = TRUE
    , plot_dir = "figures/type_frequencies"
) {
  
  scenario = match.arg(scenario)
  
  clrs = function(freqs) {
    hcl.colors(12, palette = "Mako")[
      cut(freqs, seq(0, 1, length.out = 12))
    ]
  }
  
  out_lst = lapply(
    models
    , \(i) {
      
      # if (i == "ERA5") return(NULL)
      
      gcm = i
      
      gcm_idx = grep(gcm, type_files)
      
      types = read.csv(type_files[gcm_idx])
      
      if (scenario != "all") {
        types = types[types$scenario == scenario, ]
      }
      
      target_freqs = as.data.frame(table(types$wtype))
      names(target_freqs) = c("som_classes", "Freq")
      target_freqs$relative = target_freqs$Freq / sum(target_freqs$Freq)
      
      stats_table = compare_freqs(
        master_freqs$Freq
        , target_freqs$Freq
      )
      
      # crltn = round(cor(target_freqs$relative, master_freqs$relative), 3)
      # csq = chisq.test(
      #   rbind(
      #     master_freqs$relative
      #     , target_freqs$relative
      #   )
      #   , simulate.p.value = TRUE
      #   , B = 10000
      # )
      # csq_stat = csq$statistic
      # csq_pval = csq$p.value
      
      if (plot) {
        
        stopifnot(
          "need ggplot2" = 
            requireNamespace(
              "ggplot2"
              , quietly = TRUE
            )
        )
        
        stopifnot(
          "need patchwork" = 
            requireNamespace(
              "patchwork"
              , quietly = TRUE
            )
        )
        
        plot_df = data.frame(
          source = factor(
            rep(c(master, gcm), each = 12)
            , levels = c(gcm, master)
          )
          , som_classes = rep(master_freqs$som_classes, 2)
          , frequences = c(
            master_freqs$relative
            , target_freqs$relative
          )
        )
        
        master_plot = ggplot2::ggplot(
          data = plot_df
          , mapping = ggplot2::aes(x = som_classes, y = frequences, fill = source)
        ) +
          ggplot2::geom_col(position = "dodge") +
          ggplot2::scale_fill_discrete(name = "", palette = c("darkred", "grey90")) +
          # ylim(0, 0.2) +
          ggplot2::ggtitle(
            label = sprintf("Weather Type Frequency (%s)", scenario)
            , subtitle = sprintf(
              "Hellinger Distance: %s | Jensen-Shannon Divergence: %s | Overlap: %s%%"
              , round(stats_table$hellinger, 3)
              , round(stats_table$jsd, 3)
              , round(stats_table$overlap * 100, 0)
            )) +
          ggplot2::xlab("SOM Class") +
          ggplot2::ylab("Relative Frequency") +
          ggplot2::theme_minimal() +
          ggplot2::coord_cartesian(ylim = c(0, 0.2))
        
        png_file = file.path(
          plot_dir
          , sprintf(
            "%s_%s_type_frequencies.png"
            , gcm
            , scenario
          )
        )
        
        png(filename = png_file, width = 30, height = 10, units = "cm", res = 150)
        print(master_plot)
        dev.off()
        
        # target_plot = ggplot(
        #   data = target_freqs
        #   , mapping = aes(som_classes, relative)
        # ) +
        #   geom_col(fill = clrs(target_freqs$relative)) +
        #   scale_fill_discrete() +
        #   ggtitle(
        #     sprintf(
        #       "SOM Frequencies %s | Corellation: %s"
        #       , gcm
        #       , crltn
        #     )
        #   ) +
        #   xlab("SOM Classes") +
        #   ylab("Relative Frequency") +
        #   theme_minimal()
        # 
        # combi_plot = patchwork::wrap_plots(
        #   master_plot
        #   , target_plot
        #   , nrow = 2
        # )
        
      }
      
      out_table = data.frame(
        target = gcm
        , master = master
        # , correlation = crltn
        # , chisq = csq_stat
        # , chisqp = csq_pval
      )
      
      out_table = cbind(
        out_table
        , stats_table
      )
      
      return(
        list(
          plt = master_plot
          , cor = out_table
        )
      )
      
    }
  )
  
  names(out_lst) = models
  return(out_lst)
  
}

som_mat = readRDS("data/som/master_som_output.rds")
meta_table = read.csv("data/som_meta/som_metadata.csv")

## MASTER SOM
master_som_classes = som_mat$unit.classif
master_freq = as.data.frame(table(master_som_classes))
names(master_freq) = c("som_classes", "Freq")
master_freq$relative = master_freq$Freq / sum(master_freq$Freq)

fls = list.files("data/types", full.names = TRUE)

gcms = meta_table$dataset

master_som_correlations = calculateSOMCorrelation(
  master_freqs = master_freq
  , master = "Master SOM"
  , type_files = fls
  , models = gcms
  , scenario = "all"
  , plot = TRUE
)

master_som_plts = lapply(master_som_correlations, "[[", 1)
master_som_cors = do.call(rbind, lapply(master_som_correlations, "[[", 2))

write.csv(
  master_som_cors
  , "data/type_frequencies/all/frequency_stats_all.csv"
  , row.names = FALSE
)

## historic - ERA5 as master
idx = grep("ERA5", fls)

era = read.csv(fls[idx])
# era = era[era$date <= "2014-08-30", ]

master_som_classes = era$wtype
master_freq = as.data.frame(table(master_som_classes))
names(master_freq) = c("som_classes", "Freq")
master_freq$relative = master_freq$Freq / sum(master_freq$Freq)

era5_som_correlations = calculateSOMCorrelation(
  master_freqs = master_freq
  , master = "ERA SOM"
  , type_files = fls
  , models = gcms
  , scenario = "historic"
  , plot = TRUE
)

era5_som_plts = lapply(era5_som_correlations, "[[", 1)
era5_som_cors = do.call(rbind, lapply(era5_som_correlations, "[[", 2))

write.csv(
  era5_som_cors
  , "data/type_frequencies/historic/frequency_stats_historic.csv"
  , row.names = FALSE
)
