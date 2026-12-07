library(kohonen)

fls = list.files(
  "data/som_mats"
  , full.names = TRUE
)

jnk = do.call(
  rbind
  , lapply(
    seq(fls)
    , \(i) {
      cat(
        sprintf(
          "\n reading %s - [%s of %s]"
          , fls[i]
          , i
          , length(fls)
        )
      )
      readRDS(fls[i])
    }
  )
)

system.time({
  output = som(jnk, grid = somgrid(4, 3, "rectangular"))
})

saveRDS(output, "data/som/master_som_output.rds")
