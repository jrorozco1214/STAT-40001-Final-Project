read_data = function(file, module = c("icu", "hosp")) {
  module = match.arg(module)

  data_dir = Sys.getenv("DATA_DIR")
  if (data_dir == "") stop("DATA_DIR is not set. Add it to .Renviron and restart R.")

  path <- file.path(data_dir, module, paste0(file, ".csv"))
  if (!file.exists(path)) stop("File not found: ", path)

  read.csv(path)
}