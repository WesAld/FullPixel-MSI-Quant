# Runs the isolated aggregation worker on a checksum-frozen job. No extraction,
# region reassignment, automatic manuscript promotion or global validation update.
fpq_roi_quantify_arrays <- function(job_path, output_directory, python="python",
                                    repository_root=fpq_repo_root()) {
 if(!file.exists(job_path))stop("Regional worker job not found")
 if(file.exists(output_directory)||dir.exists(output_directory))stop("Regional output already exists")
 worker<-file.path(repository_root,"tools/spatial_roi_quantification_worker.py")
 processx::run(python,c(worker,"--job",normalizePath(job_path,winslash="/"),
                      "--output",normalizePath(output_directory,winslash="/",mustWork=FALSE)),
              error_on_status=TRUE,echo=FALSE)
 manifest<-jsonlite::read_json(file.path(output_directory,"Run_Manifest.json"))
 if(!identical(manifest$extraction_performed,FALSE)||!identical(manifest$normalization_performed,FALSE))
   stop("Unexpected regional worker processing contract")
 list(path=output_directory,manifest=manifest)
}
