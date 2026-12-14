library(ssh)

meta_table = read.csv(
  "data/som_meta/som_metadata.csv"
)

bbox_south_germany = c(7, 47, 13, 51)

## setup remote and local for queries directly on the hpc
base_url = "/home/titan/gwgk/gwgkfu0h/CMIP6_ERA5_AXEL/CMIP6_regridded_data"
local_server_name = "localtitan"

sessn = ssh_connect(
  "gwgk102h@csnhr"
  , keyfile = "~/.ssh/id_ed25519"
)

# create config for local server
system(
  sprintf(
    'rclone config create %s sftp ssh="ssh gwgk102h@csnhr.nhr.fau.de"'
    , local_server_name
  )
)

# run local server
system(
  sprintf(
    'rclone serve http %s:%s --addr localhost:8080 &'
    , local_server_name
    , base_url
  )
)

# list relevant files on the hpc
lscommand = sprintf(
  "ls %s"
  , base_url
)

models <- ssh::ssh_exec_internal(sessn, lscommand)
dirs = strsplit(rawToChar(models$stdout), "\\n")[[1]]

variable = "tasmin"
subdirs = c("historical", "ssp245")

dirs_titan = sprintf(
  paste0(
    file.path(
      dirs, rep(subdirs, each = length(dirs))
    )
    , "/%s"
  )
  , variable
)

ncfiles = ssh::ssh_exec_internal(
  sessn
  , sprintf(
    "ls %s/%s"
    , base_url
    , dirs_titan
  )
)

ncfiles = strsplit(rawToChar(ncfiles$stdout), "\\n")[[1]]

fls = sprintf(
  "%s/%s"
  # , base_url
  , dirs_titan
  , ncfiles
)

# loop over selected models, extract south germany and save locally
selected_models = c(
  "ACCESS-CM2"
  , "CanESM5"
  , "HadGEM3-GC31-LL"
  , "UKESM1-0-LL"
)

for (gcm in selected_models) {
  
  cat(
    sprintf(
      "\nextracting %s for southern germany from %s \n"
      , variable
      , gcm
    )
  )
  
  gcm_fls = fls[grep(gcm, fls)]
  
  file_list = sprintf(
    "data/virtual/%s_files_list.txt"
    , gcm
  )
  
  writeLines(
    gcm_fls
    , file_list
  )
  
  vrt_file = sprintf(
    "data/virtual/%s_layers.vrt"
    , gcm
  )
  
  vrt_cmd = sprintf(
    "gdal raster stack /vsicurl/http://localhost:8080/%s /vsicurl/http://localhost:8080/%s %s --overwrite"
    , gcm_fls[1]
    , gcm_fls[2]
    , vrt_file
  )
  
  system(vrt_cmd)
  
  out_tif = sprintf(
    "data/south_germany/%s/%s_clip.tif"
    , variable
    , gcm
  )
  
  if (!exists(dirname(out_tif))) {
    dir.create(dirname(out_tif), showWarnings = FALSE)
  }
  
  clip_cmd = sprintf(
    "gdal raster clip --bbox=%s %s %s --overwrite"
    , paste(bbox_south_germany, collapse = ",")
    , vrt_file
    , out_tif
  )
  
  system(clip_cmd)
  
}
# 
# jnk = terra::rast("data/south_germany/ACCESS-CM2_clip.tif")
# 
# wgts = jnk[[1]]
# terra::values(wgts) = remote::getWeights(jnk)
# wjnk = terra::global(jnk, fun = "mean", weights = wgts)
# plot(wjnk$weighted_mean, type = "l")
