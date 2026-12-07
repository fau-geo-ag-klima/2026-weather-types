library(ssh)

base_url = "/home/titan/gwgk/gwgkfu0h/CMIP6_ERA5_AXEL/CMIP6_regridded_data"

sessn = ssh_connect(
  "gwgk102h@csnhr"
  , keyfile = "~/.ssh/id_ed25519"
)

lscommand = sprintf(
  "ls %s"
  , base_url
)

models <- ssh::ssh_exec_internal(sessn, lscommand)
dirs = strsplit(rawToChar(models$stdout), "\\n")[[1]]


## historical files ============================================================
histfiles = file.path(
  dirs, "historical/psl"
)

ncfiles_hitorical = ssh::ssh_exec_internal(
  sessn
  , sprintf(
    "ls %s/%s"
    , base_url
    , histfiles
  )
)
psl_files_historical = strsplit(rawToChar(ncfiles_hitorical$stdout), "\\n")[[1]]

psl_hist_to_download = sapply(
  seq(psl_files_historical)
  , \(i) {
    sprintf(
      "%s/%s/%s"
      , base_url
      , histfiles[i]
      , psl_files_historical[i]
    )
  }
)

for (file in psl_hist_to_download) {
  scp_download(
    sessn
    , files = file
    , to = "/home/tim/tappelhans/uni/fau/geographie/ag_moelg/forschung/2026_weather_types/data/psl/historical"
  )
}

## ssp245 files ================================================================
ssp245files = file.path(
  dirs, "ssp245/psl"
)

ncfiles_ssp245 = ssh::ssh_exec_internal(
  sessn
  , sprintf(
    "ls %s/%s"
    , base_url
    , ssp245files
  )
)
psl_files_ssp245 = strsplit(rawToChar(ncfiles_ssp245$stdout), "\\n")[[1]]

psl_ssp245_to_download = sapply(
  seq(psl_files_ssp245)
  , \(i) {
    sprintf(
      "%s/%s/%s"
      , base_url
      , ssp245files[i]
      , psl_files_ssp245[i]
    )
  }
)

for (file in psl_ssp245_to_download) {
  scp_download(
    sessn
    , files = file
    , to = "/home/tim/tappelhans/uni/fau/geographie/ag_moelg/forschung/2026_weather_types/data/psl/ssp245"
  )
}
