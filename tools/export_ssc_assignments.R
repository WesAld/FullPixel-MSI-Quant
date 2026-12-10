# User-facing CLI; the Shiny module exposes the same utility without scripting.
args <- commandArgs(trailingOnly=TRUE)
if(length(args)<5L) stop("Usage: export_ssc_assignments.R repository fit.rds acquisition_map.csv output.xlsx model")
source(file.path(args[1],"R","backend_core.R"))
source(file.path(args[1],"R","spatial_roi_service.R"))
map <- fpq_roi_read_table(args[3]);p <- fpq_roi_from_rds(args[2],map,args[5])
fpq_roi_export_ssc(args[4],p,list(model=args[5],source_ssc_sha256=digest::digest(file=args[2],algo="sha256")))
