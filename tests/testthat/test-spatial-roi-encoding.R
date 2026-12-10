test_that("UTF-8 assignment CSVs replay across character locales without substitution", {
  original <- Sys.getlocale("LC_CTYPE")
  on.exit(suppressWarnings(Sys.setlocale("LC_CTYPE", original)), add = TRUE)
  requested <- if (.Platform$OS.type == "windows")
    c("C", "English_United States.1252", "English_United States.utf8")
    else c("C", "C.UTF-8")
  locales <- requested[vapply(requested, function(v)
    nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", v))), logical(1))]
  expect_true("C" %in% locales)
  if (.Platform$OS.type == "windows") expect_length(locales, 3L)
  names <- list("Ordinary ASCII", "001", "NA", intToUtf8(c(67,84,82,76,32,937,32,946)),
    intToUtf8(c(67,97,102,233,32,197,32,252)),
    intToUtf8(c(26631,26412,32,1044,1086,1079,1072)), 'Dose, "quoted"')
  p <- data.frame(acquisition_id="A", spectrum_index_0based=0:3,
    spectrum_id=sprintf("%04d",1:4), x=c(1,2,4,5), y=1, z=1, cluster="1", ssc_model_id="fixture")
  config <- fpq_roi_registry(list(acquisitions=list(A=list(selected_clusters="1",
    anchors=list(list(region="CTRL",x_min=1,x_max=1,y_min=1,y_max=1,minimum_overlap=1),
      list(region="PVL",x_min=4,x_max=4,y_min=1,y_max=1,minimum_overlap=1))))))
  assigned <- fpq_roi_assign(p,config); hash <- fpq_roi_hash(assigned)
  directory <- tempfile("encoding-"); dir.create(directory)
  for (export_locale in locales) for (i in seq_along(names)) {
    suppressWarnings(Sys.setlocale("LC_CTYPE",export_locale))
    c <- fpq_roi_rename(config,"A","CTRL",names[[i]])
    pixels <- fpq_roi_label_pixels(assigned,c)
    f <- file.path(directory,paste0(match(export_locale,locales),"-",i,".csv"))
    fpq_roi_export(f,pixels,c,approved=TRUE)
    bytes <- readBin(f,"raw",n=file.info(f)$size)
    text <- rawToChar(bytes)
    expect_false(is.na(iconv(text,from="UTF-8",to="UTF-8",sub=NA)))
    escaped <- gsub('"','""',enc2utf8(names[[i]]),fixed=TRUE,useBytes=TRUE)
    expect_true(grepl(escaped,text,fixed=TRUE,useBytes=TRUE))
    sidecar_hash <- fpq_hash_file(paste0(f,".roi.json"))
    for (import_locale in locales) {
      suppressWarnings(Sys.setlocale("LC_CTYPE",import_locale))
      v <- fpq_roi_replay(f,p,TRUE)
      expect_identical(fpq_roi_hash(v$pixels),hash)
      expect_silent(fpq_roi_check_labels(v$pixels,v$config))
      expect_true(names[[i]] %in% v$pixels$specimen_name)
      expect_identical(fpq_hash_file(paste0(f,".roi.json")),sidecar_hash)
    }
  }
  # Metadata remains strictly checked; the membership digest is not a name digest.
  f <- file.path(directory,"metadata.csv")
  altered <- fpq_roi_label_pixels(assigned,config); altered$specimen_name[1] <- "Corrupted"
  fpq_roi_export(f,fpq_roi_label_pixels(assigned,config),config,approved=TRUE)
  fpq_roi_write_csv_utf8(altered,f,row.names=FALSE,na="")
  v <- fpq_roi_replay(f,p,TRUE)
  expect_error(fpq_roi_check_labels(v$pixels,v$config),"Specimen metadata")
  altered$experimental_region[1] <- "PVL"
  fpq_roi_write_csv_utf8(altered,f,row.names=FALSE,na="")
  expect_error(fpq_roi_replay(f,p,TRUE),"Assignment checksum mismatch")
  # Legacy ASCII CSVs remain readable; malformed UTF-8 is never guessed.
  f <- file.path(directory,"ascii.csv")
  fpq_roi_export(f,fpq_roi_label_pixels(assigned,config),config,approved=TRUE)
  utils::write.csv(fpq_roi_label_pixels(assigned,config),f,row.names=FALSE,na="")
  expect_identical(fpq_roi_hash(fpq_roi_replay(f,p,TRUE)$pixels),hash)
  malformed <- file.path(directory,"invalid.csv");writeBin(as.raw(c(120,10,255,10)),malformed)
  expect_error(fpq_roi_read_table(malformed),"valid UTF-8")
})

test_that("public launcher establishes a UTF-8 rendering locale without defining CSV encoding", {
 old<-Sys.getlocale("LC_CTYPE");on.exit(suppressWarnings(Sys.setlocale("LC_CTYPE",old)),add=TRUE)
 e<-new.env(parent=globalenv());sys.source(file.path(fpq_repo_root(),"tools/launch_app.R"),envir=e)
 suppressWarnings(Sys.setlocale("LC_CTYPE","C"))
 selected<-e$fpq_launcher_character_locale()
 expect_match(selected,"utf-?8|65001",ignore.case=TRUE)
 value<-intToUtf8(c(945,32,26631,26412))
 expect_identical(capture.output(cat(value)),value)
})
