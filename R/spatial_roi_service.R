# Isolated ROI assignment/import policy. No spectrum intensity extraction.
fpq_roi_schema_version <- "1.0.0"

fpq_roi_software_provenance <- function(root) {
  files<-c("R/spatial_roi_service.R","R/shiny_module_spatial_roi.R","app/www/spatial_roi_viewer.js","tools/spatial_roi_acquisition_map.py")
  list(base_application_version=readLines(file.path(root,"VERSION"),warn=FALSE)[1],module_schema=fpq_roi_schema_version,
    release_status="v2.1.0",R=as.character(getRversion()),
    source_sha256=setNames(lapply(files,function(f)digest::digest(file=file.path(root,f),algo="sha256")),files))
}

fpq_roi_validate_map <- function(x) {
  required <- c("acquisition_id", "spectrum_index_0based", "spectrum_id", "x", "y", "z")
  if (!is.data.frame(x) || !all(required %in% names(x)) || !nrow(x)) stop("Incomplete original acquisition map")
  x <- x[, unique(c(required, intersect(c("cluster", "ssc_model_id"), names(x)))), drop = FALSE]
  for (k in c("acquisition_id", "spectrum_id")) {
    x[[k]] <- as.character(x[[k]])
    if (anyNA(x[[k]]) || any(!nzchar(x[[k]]))) stop("Empty acquisition/spectrum identity")
  }
  for (k in c("spectrum_index_0based", "x", "y", "z")) {
    v <- suppressWarnings(as.numeric(x[[k]]))
    if (any(!is.finite(v)) || any(v != floor(v)) || any(abs(v) > 2^53)) stop("Coordinates/indices require exact finite integers")
    x[[k]] <- v
  }
  if (any(x$spectrum_index_0based < 0)) stop("Negative spectrum index")
  key <- function(cols) do.call(paste, c(x[cols], sep = "\034"))
  if (anyDuplicated(key(c("acquisition_id", "spectrum_index_0based"))) ||
      anyDuplicated(key(c("acquisition_id", "x", "y", "z"))) ||
      anyDuplicated(key(c("acquisition_id", "spectrum_id")))) stop("Duplicate pixel identity/coordinate")
  if ("cluster" %in% names(x)) {
    x$cluster <- as.character(x$cluster)
    if (anyNA(x$cluster) || any(!nzchar(x$cluster))) stop("Missing SSC cluster: filtered/incomplete segmentation rejected")
  }
  x[order(x$acquisition_id, x$spectrum_index_0based), , drop = FALSE]
}

fpq_roi_join_ssc <- function(map, segmentation) {
  map <- fpq_roi_validate_map(map)
  seg <- as.data.frame(segmentation, stringsAsFactors = FALSE)
  if("schema_version"%in%names(seg) && any(is.na(seg$schema_version)|as.character(seg$schema_version)!=fpq_roi_schema_version))stop("Unsupported SSC schema")
  if (!all(c("x", "y", "cluster") %in% names(seg))) stop("SSC columns x,y,cluster required")
  if (!"acquisition_id" %in% names(seg)) {
    if (length(unique(map$acquisition_id)) != 1L) stop("SSC acquisition identity required for multiple acquisitions")
    seg$acquisition_id <- unique(map$acquisition_id)
  }
  if (!"z" %in% names(seg)) {
    if (length(unique(map$z)) != 1L) stop("2D SSC cannot identify multiple z planes")
    seg$z <- unique(map$z)
  }
  for (k in c("x", "y", "z")) {
    seg[[k]] <- suppressWarnings(as.numeric(seg[[k]]))
    if (any(!is.finite(seg[[k]])) || any(seg[[k]] != floor(seg[[k]]))) stop("Invalid SSC coordinate")
  }
  key <- function(d) do.call(paste, c(d[c("acquisition_id", "x", "y", "z")], sep = "\034"))
  a <- key(map); b <- key(seg)
  if (anyDuplicated(b) || length(a) != length(b) || !setequal(a, b)) stop("SSC coordinates do not exactly cover acquisition; filtered/extra/ambiguous pixels rejected")
  j <- match(a, b)
  for (k in intersect(c("spectrum_index_0based", "spectrum_id"), names(seg)))
    if (!identical(as.character(map[[k]]), as.character(seg[[k]][j]))) stop("SSC spectrum identity mismatch")
  map$cluster <- as.character(seg$cluster[j])
  if (anyNA(map$cluster) || any(!nzchar(map$cluster))) stop("Missing SSC assignments")
  map$ssc_model_id <- if ("ssc_model_id" %in% names(seg)) as.character(seg$ssc_model_id[j]) else "explicit_external_model"
  fpq_roi_validate_map(map)
}

fpq_roi_is_xlsx <- function(path) {
 con<-file(path,"rb");on.exit(close(con));identical(readBin(con,"raw",2L),as.raw(c(80,75)))
}

# CSV interchange is UTF-8, independent of the process/native character locale.
# Parse marked UTF-8 bytes without transcoding through a Windows code page.
fpq_roi_read_csv_utf8 <- function(path, ...) {
  bytes <- readBin(path, "raw", n = file.info(path)$size)
  if (length(bytes) >= 3L && identical(bytes[1:3], as.raw(c(239,187,191))))
    bytes <- bytes[-(1:3)]
  text <- rawToChar(bytes)
  if (is.na(iconv(text, from = "UTF-8", to = "UTF-8", sub = NA)))
    stop("CSV must contain valid UTF-8; no character substitution is permitted")
  Encoding(text) <- "UTF-8"
  args <- list(...)
  # Identity and display fields are text even when they look numeric ("001").
  # Preserve numeric inference for coordinate/count/intensity fields.
  fields <- names(utils::read.csv(text=text,encoding="UTF-8",nrows=0L,check.names=FALSE))
  classes <- args$colClasses
  if (is.null(classes) || !is.null(names(classes))) {
    mapped <- setNames(rep(NA_character_,length(fields)),fields)
    if (!is.null(classes)) mapped[intersect(names(classes),fields)] <- classes[intersect(names(classes),fields)]
    identifiers <- c("acquisition_id","spectrum_id","cluster","ssc_model_id",
      "component_id","experimental_region","assignment_status","inclusion_status",
      "region_id","specimen_name","condition","biological_specimen_id",
      "feature_id","original_feature_id","target_id","variant","comparison_id",
      "numerator_name","reference_name","numerator_region_id","reference_region_id")
    mapped[intersect(identifiers,fields)] <- "character"
    args$colClasses <- mapped
  }
  do.call(utils::read.csv,c(list(text=text,encoding="UTF-8"),args))
}

fpq_roi_write_csv_utf8 <- function(x, path, row.names = FALSE, na = "") {
  if (!identical(row.names, FALSE)) stop("Portable ROI CSVs do not use row names")
  # Binary UTF-8 output avoids write.table's native-code-page translation,
  # including conversion that can precede a fileEncoding connection encoder.
  quote_text <- function(v) {
    out <- paste0('"', gsub('"', '""', enc2utf8(as.character(v)),
                           fixed = TRUE, useBytes = TRUE), '"')
    out[is.na(v)] <- na
    Encoding(out) <- "UTF-8"
    out
  }
  columns <- lapply(x, function(v) {
    if (is.factor(v) || is.character(v)) return(quote_text(v))
    if (is.numeric(v)) out <- sprintf("%.17g", v)
    else if (is.logical(v)) out <- as.character(v)
    else stop("Unsupported portable CSV column type")
    out[is.na(v)] <- na
    out
  })
  lines <- c(paste(quote_text(names(x)), collapse = ","),
             if (nrow(x)) do.call(paste, c(columns, sep = ",")) else character())
  writeBin(charToRaw(enc2utf8(paste0(paste(lines, collapse = "\n"), "\n"))), path)
  invisible(path)
}

fpq_roi_read_table <- function(path, sheet = NULL) {
  if (fpq_roi_is_xlsx(path)) {
    sheets <- openxlsx::getSheetNames(path)
    if("Manifest"%in%sheets) {
      m<-openxlsx::read.xlsx(path,sheet="Manifest",check.names=FALSE,na.strings=character())
      v<-if(all(c("key","value")%in%names(m)))m$value[m$key=="schema_version"] else if("schema_version"%in%names(m))m$schema_version else NULL
      if(!is.null(v)&&(length(v)!=1L||is.na(v)||as.character(v)!=fpq_roi_schema_version))stop("Unsupported workbook schema")
    }
    if (is.null(sheet)) sheet <- if ("Pixels" %in% sheets) "Pixels" else sheets[[1L]]
    openxlsx::read.xlsx(path, sheet = sheet, check.names = FALSE,na.strings=character())
  } else fpq_roi_read_csv_utf8(path, check.names = FALSE, stringsAsFactors = FALSE, na.strings = "")
}

fpq_roi_export_ssc <- function(path,pixels,provenance=list()) {
  if(file.exists(path))stop("Refusing to overwrite")
  p<-fpq_roi_validate_map(pixels)
  if(!"cluster"%in%names(p))stop("No SSC assignments")
  meta<-list(schema_version=fpq_roi_schema_version,acquisition_map_sha256=fpq_roi_map_hash(p),
    model_provenance=provenance,SSC_object_provenance=attr(pixels,"ssc_provenance"))
  if(grepl("\\.csv$",path,ignore.case=TRUE)) {
    fpq_roi_write_csv_utf8(p,path,row.names=FALSE,na="")
    jsonlite::write_json(meta,paste0(path,".ssc.json"),pretty=TRUE,auto_unbox=TRUE,digits=NA)
  } else openxlsx::write.xlsx(list(Manifest=data.frame(schema_version=fpq_roi_schema_version),Pixels=p,
    Provenance=data.frame(json=jsonlite::toJSON(meta,auto_unbox=TRUE,digits=NA,null="null"))),path,overwrite=FALSE)
  invisible(path)
}

fpq_roi_from_rds <- function(path, map, model = NULL) {
  if (!requireNamespace("Cardinal", quietly = TRUE)) stop("Cardinal required; no automatic installation")
  fit <- readRDS(path) # MSI.EAGLE *.RData SSC caches are saveRDS objects.
  if (!inherits(fit, "SpatialShrunkenCentroids")) {
    if (is.null(model) || !(is.list(fit) || inherits(fit,"ResultsList"))) stop("Explicit SSC model selection required")
    idx <- if (model %in% names(fit)) match(model, names(fit)) else suppressWarnings(as.integer(model))
    if (length(idx) != 1L || is.na(idx) || idx < 1L || idx > length(fit)) stop("Unknown SSC model")
    fit <- fit[[idx]]
  }
  if (!inherits(fit, "SpatialShrunkenCentroids")) stop("Unsupported SSC object")
  co <- as.data.frame(Cardinal::coord(fit))
  if (length(fit$class) != nrow(co)) stop("SSC class/coordinate length mismatch")
  co$cluster <- as.character(fit$class)
  co$ssc_model_id <- paste0(basename(path), "::", if (is.null(model)) "single" else model)
  pixels <- fpq_roi_join_ssc(map, co)
  attr(pixels, "ssc_provenance") <- list(source_sha256 = digest::digest(file = path, algo = "sha256"), model = model,
    Cardinal = as.character(utils::packageVersion("Cardinal")), parameters = capture.output(str(fit@metadata, max.level = 1)))
  pixels
}

fpq_roi_components <- function(pixels, eligible) {
  n <- nrow(pixels); labels <- integer(n); queue <- integer(n); num <- 0L
  key <- function(x, y, z, a) paste(a, x, y, z, sep = "|")
  lookup <- new.env(hash = TRUE, parent = emptyenv(), size = max(29L, n))
  for (i in which(eligible)) lookup[[key(pixels$x[i], pixels$y[i], pixels$z[i], pixels$acquisition_id[i])]] <- i
  for (seed in which(eligible)) {
    if (labels[seed] != 0L) next
    num <- num + 1L; head <- 1L; tail <- 1L; queue[1L] <- seed; labels[seed] <- num
    while (head <= tail) {
      i <- queue[head]; head <- head + 1L
      x <- pixels$x[i]; y <- pixels$y[i]; z <- pixels$z[i]; a <- pixels$acquisition_id[i]
      keys <- c(key(x-1,y,z,a), key(x+1,y,z,a), key(x,y-1,z,a), key(x,y+1,z,a))
      for (k in keys) {
        j <- lookup[[k]]
        if (!is.null(j) && labels[j] == 0L) { tail <- tail + 1L; queue[tail] <- j; labels[j] <- num }
      }
    }
  }
  labels
}

fpq_roi_inside <- function(p, rect) {
  ok <- rep(TRUE, nrow(p))
  for (axis in c("x", "y", "z")) {
    for (side in c("min", "max")) {
      v <- rect[[paste0(axis, "_", side)]]
      if (!is.null(v)) {
        if(length(v)!=1L||!is.numeric(v)||!is.finite(v))stop("Geometry requires finite scalar bounds")
        ok <- ok & if (side == "min") p[[axis]] >= v else p[[axis]] <= v
      }
    }
    lo<-rect[[paste0(axis,"_min")]];hi<-rect[[paste0(axis,"_max")]]
    if(!is.null(lo)&&!is.null(hi)&&lo>hi)stop("Reversed geometry bounds")
  }
  if (!is.null(rect$acquisition_id)) ok <- ok & p$acquisition_id == rect$acquisition_id
  ok
}

fpq_roi_assign <- function(pixels, config) {
  if (!is.null(config$acquisitions)) {
    out <- lapply(unique(pixels$acquisition_id), function(a) {
      cfg <- config$acquisitions[[a]]
      if (is.null(cfg)) stop("Missing acquisition-specific configuration")
      fpq_roi_assign(pixels[pixels$acquisition_id == a,,drop=FALSE],cfg)
    })
    return(do.call(rbind,out))
  }
  p <- fpq_roi_validate_map(pixels)
  if (!"cluster" %in% names(p)) stop("Import SSC first")
  connectivity<-config$connectivity %||% 4L
  if(length(connectivity)!=1L||!is.numeric(connectivity)||!is.finite(connectivity)||connectivity!=4)stop("Only four-neighbour connectivity is validated")
  selected <- as.character(unlist(config$selected_clusters))
  candidate <- p$cluster %in% selected
  for (b in config$boundaries %||% list()) {
    if (!b$axis %in% c("x", "y") || !is.finite(b$value) || !is.finite(b$band) || b$band < 0) stop("Invalid separator")
    candidate <- candidate & abs(p[[b$axis]] - b$value) > b$band
  }
  p$component_id <- ""; p$experimental_region <- ""; p$assignment_status <- ifelse(candidate, "detached_or_unassigned", "unselected_or_boundary")
  regions <- unique(vapply(config$anchors %||% list(), function(a) as.character(a$region), ""))
  claims <- matrix(FALSE, nrow(p), length(regions)); colnames(claims) <- regions
  components <- vector("list", length(regions))
  for (r in seq_along(regions)) {
    eligible <- candidate
    domain <- config$domains[[regions[r]]]
    if (!is.null(domain)) eligible <- eligible & fpq_roi_inside(p, domain)
    labs <- fpq_roi_components(p, eligible); components[[r]] <- labs; keep <- integer()
    for (a in config$anchors) {
      if (!identical(as.character(a$region), regions[r])) next
      inside <- fpq_roi_inside(p, a)
      overlap <- tabulate(labs[inside] + 1L, nbins = max(labs) + 1L)[-1L]
      minimum <- a$minimum_overlap %||% config$minimum_overlap %||% 10L
      if(length(minimum)!=1L||!is.numeric(minimum)||!is.finite(minimum)||minimum!=floor(minimum)||minimum<1)stop("Minimum overlap must be a positive integer")
      keep <- union(keep, which(overlap >= minimum))
    }
    claims[, r] <- labs %in% keep & labs > 0L
  }
  nclaims <- if (length(regions)) rowSums(claims) else integer(nrow(p))
  for (r in seq_along(regions)) {
    take <- claims[,r] & nclaims == 1L; p$experimental_region[take] <- regions[r]
    p$component_id[take] <- paste0(regions[r], ":", components[[r]][take]); p$assignment_status[take] <- "assigned"
  }
  p$assignment_status[nclaims > 1L] <- "ambiguous"
  for (q in config$qc_regions %||% list()) {
    take <- fpq_roi_inside(p, q) & nclaims == 0L
    p$experimental_region[take] <- q$region; p$assignment_status[take] <- "retained_qc"
  }
  p$inclusion_status <- ifelse(p$assignment_status == "assigned", "included", "retained_not_specimen")
  p
}

fpq_roi_hash <- function(pixels) {
  cols <- c("acquisition_id","spectrum_index_0based","spectrum_id","x","y","z","cluster","ssc_model_id","component_id","experimental_region","assignment_status","inclusion_status")
  if (!all(cols %in% names(pixels))) stop("Assignment columns incomplete")
  p <- pixels[order(pixels$acquisition_id, pixels$spectrum_index_0based),cols,drop=FALSE]
  for (k in setdiff(cols,c("spectrum_index_0based","x","y","z"))) { p[[k]] <- as.character(p[[k]]); p[[k]][is.na(p[[k]])] <- "" }
  for (k in c("spectrum_index_0based","x","y","z")) p[[k]] <- as.numeric(p[[k]])
  rownames(p) <- NULL
  digest::digest(jsonlite::toJSON(p, dataframe="rows",digits=NA,na="null",auto_unbox=TRUE),algo="sha256",serialize=FALSE)
}

fpq_roi_map_hash <- function(pixels) {
  p <- fpq_roi_validate_map(pixels)[,c("acquisition_id","spectrum_index_0based","spectrum_id","x","y","z"),drop=FALSE]
  rownames(p)<-NULL
  digest::digest(jsonlite::toJSON(p,dataframe="rows",digits=NA,rownames=FALSE),algo="sha256",serialize=FALSE)
}

fpq_roi_export <- function(path, pixels, config, provenance=list(), approved=FALSE, extra=list()) {
  if (file.exists(path)) stop("Refusing to overwrite an existing assignment export")
  fpq_roi_validate_map(pixels)
  if (approved && any(pixels$assignment_status == "ambiguous")) stop("Conflicting assignments cannot be approved")
  manifest <- data.frame(key=c("schema_version","assignment_sha256","acquisition_map_sha256","approval","scope"), value=c(fpq_roi_schema_version,fpq_roi_hash(pixels),fpq_roi_map_hash(pixels),if(approved) "approved" else "draft","assignment_only_no_regional_intensity_extraction"))
  conf <- data.frame(json=jsonlite::toJSON(config,auto_unbox=TRUE,digits=NA,null="null"))
  if (nchar(conf$json) > 32700) stop("Configuration exceeds Excel cell limit; split into versioned records")
  if (grepl("\\.csv$",path,ignore.case=TRUE)) {
    fpq_roi_write_csv_utf8(pixels,path,row.names=FALSE,na="")
    jsonlite::write_json(list(manifest=manifest,config=config,provenance=provenance),paste0(path,".roi.json"),auto_unbox=TRUE,pretty=TRUE,digits=NA)
  } else {
    wb <- openxlsx::createWorkbook()
    sheets <- c(list(Manifest=manifest,Pixels=pixels,Configuration=conf,
      Provenance=data.frame(json=jsonlite::toJSON(provenance,auto_unbox=TRUE,digits=NA,null="null"))),extra)
    for(n in names(sheets)) {
      if(nrow(sheets[[n]])>1048575L) stop("Excel row limit exceeded")
      openxlsx::addWorksheet(wb,n);openxlsx::writeData(wb,n,sheets[[n]],keepNA=FALSE)
      openxlsx::freezePane(wb,n,firstRow=TRUE);openxlsx::addFilter(wb,n,rows=1,cols=seq_len(ncol(sheets[[n]])))
      openxlsx::addStyle(wb,n,openxlsx::createStyle(textDecoration="bold",fgFill="#E8EEF4",fontName="Arial",fontSize=10),rows=1,cols=seq_len(ncol(sheets[[n]])),gridExpand=TRUE)
      openxlsx::setColWidths(wb,n,cols=seq_len(ncol(sheets[[n]])),widths=20)
    }
    openxlsx::saveWorkbook(wb,path,overwrite=FALSE)
  }
  invisible(path)
}

fpq_roi_replay <- function(path, map, configuration=FALSE) {
  if (!fpq_roi_is_xlsx(path)) {
    meta <- jsonlite::read_json(paste0(path,".roi.json"),simplifyVector=FALSE)
    manifest <- as.data.frame(do.call(rbind,lapply(meta$manifest,unlist)),stringsAsFactors=FALSE)
    config <- meta$config; pixels <- fpq_roi_read_table(path)
  } else {
    manifest <- fpq_roi_read_table(path,"Manifest")
    config <- jsonlite::fromJSON(fpq_roi_read_table(path,"Configuration")$json[[1]],simplifyVector=FALSE)
    pixels <- fpq_roi_read_table(path,"Pixels")
  }
  m <- setNames(as.character(manifest$value),as.character(manifest$key))
  if (!identical(unname(m["schema_version"]),fpq_roi_schema_version)) stop("Unsupported ROI schema")
  if (!identical(unname(m["acquisition_map_sha256"]),fpq_roi_map_hash(map))) stop("Original acquisition map checksum mismatch")
  joined <- fpq_roi_join_ssc(map,pixels)
  key <- function(d) paste(d$acquisition_id,d$spectrum_index_0based,sep="|")
  pixels <- pixels[match(key(joined),key(pixels)),,drop=FALSE]
  for(k in c("component_id","experimental_region")) {
    pixels[[k]]<-as.character(pixels[[k]]);pixels[[k]][is.na(pixels[[k]])]<-""
  }
  # Authenticate data integrity, not user identity: this is not a digital signature.
  if (!identical(fpq_roi_hash(pixels),unname(m["assignment_sha256"]))) stop("Assignment checksum mismatch")
  if (configuration) {
    reproduced <- fpq_roi_assign(joined,config)
    if (!identical(fpq_roi_hash(reproduced),fpq_roi_hash(pixels))) stop("Configuration replay differs pixel-by-pixel")
  }
  list(pixels=pixels,config=config,approved=identical(unname(m["approval"]),"approved"))
}
