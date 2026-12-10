# Display identity and project integration; no changes to assignment mathematics.
fpq_roi_name <- function(name, existing=character(), except=NULL) {
  if(length(name)!=1L||is.na(name)||!nzchar(trimws(name)))stop("A non-empty specimen name is required")
  if(grepl("[[:cntrl:]]",name))stop("Specimen names cannot contain control characters")
  if(nchar(name,type="chars")>240L)stop("Specimen names support up to 240 characters; no silent truncation")
  if(tolower(trimws(name))%in%tolower(trimws(setdiff(existing,except))))stop("Specimen names must be distinct within this acquisition")
  enc2utf8(name)
}
fpq_roi_registry <- function(config) {
  for(a in names(config$acquisitions)) {
    c<-config$acquisitions[[a]];entries<-c$specimens %||% list()
    keys<-unique(c(as.character(unlist(c$specimen_names)),vapply(c$anchors %||% list(),function(x)x$region,"")))
    known<-vapply(entries,function(x)x$key,"")
    for(key in setdiff(keys,known))entries[[length(entries)+1L]]<-list(key=key,
      id=paste0("roi-",substr(digest::digest(paste(a,key,sep="\034"),algo="sha256",serialize=FALSE),1,24)),
      name=key,condition="",biological_specimen_id="",color=unname(fpq_roi_region_colors(seq_len(length(entries)+1L))[[length(entries)+1L]]))
    ids<-vapply(entries,function(x)x$id,"");labels<-vapply(entries,function(x)x$name,"")
    if(anyDuplicated(ids)||anyDuplicated(vapply(entries,function(x)x$key,"")))stop("Duplicate stable specimen identity")
    for(label in labels)fpq_roi_name(label)
    if(anyDuplicated(tolower(trimws(labels))))stop("Duplicate specimen display names")
    if(length(entries)>24L)stop("This workflow supports at most 24 specimens per acquisition")
    c$specimens<-entries;config$acquisitions[[a]]<-c
  }
  config$specimen_metadata_schema<-"1.0.0";config
}
fpq_roi_label_map <- function(c) setNames(vapply(c$specimens %||% list(),function(x)x$name,""),vapply(c$specimens %||% list(),function(x)x$key,""))
fpq_roi_display <- function(keys,c) {m<-fpq_roi_label_map(c);v<-unname(m[keys]);v[is.na(v)]<-keys[is.na(v)];v}
fpq_roi_rename <- function(config, acquisition, key, name, condition="", biological_specimen_id="") {
  config<-fpq_roi_registry(config);c<-config$acquisitions[[acquisition]]
  j<-match(key,vapply(c$specimens,function(x)x$key,""));if(is.na(j))stop("Unknown specimen identity")
  old<-c$specimens[[j]];name<-fpq_roi_name(name,vapply(c$specimens,function(x)x$name,""),old$name)
  c$specimens[[j]]$name<-name;c$specimens[[j]]$condition<-condition;c$specimens[[j]]$biological_specimen_id<-biological_specimen_id
  config$acquisitions[[acquisition]]<-c
  config$metadata_history<-c(config$metadata_history %||% list(),list(list(at=fpq_now(),event="specimen_metadata_updated",acquisition=acquisition,region_id=old$id,previous_name=old$name,name=name,condition=condition,biological_specimen_id=biological_specimen_id)))
  config
}
fpq_roi_label_pixels <- function(p,config) {
  p$region_id<-"";p$specimen_name<-"";p$condition<-"";p$biological_specimen_id<-""
  for(a in names(config$acquisitions))for(s in config$acquisitions[[a]]$specimens %||% list()) {
    i<-p$acquisition_id==a&p$experimental_region==s$key&p$assignment_status=="assigned"
    p$region_id[i]<-s$id;p$specimen_name[i]<-s$name;p$condition[i]<-s$condition %||% "";p$biological_specimen_id[i]<-s$biological_specimen_id %||% ""
  }
  p
}
fpq_roi_check_labels <- function(p,config) {
  expected<-fpq_roi_label_pixels(p,config)
  for(k in intersect(c("region_id","specimen_name","condition","biological_specimen_id"),names(p)))
    if(!identical(replace(as.character(p[[k]]),is.na(p[[k]]),""),as.character(expected[[k]])))stop("Specimen metadata does not match pixel export: ",k)
  invisible(TRUE)
}
fpq_roi_progress <- function(imported=FALSE,result=FALSE,approved=FALSE,conflict=FALSE,invalidated=FALSE,error=FALSE,import_started=FALSE) {
  list(import=if(error&&!imported)"attention"else if(imported)"complete"else if(import_started)"progress"else"not_started",
    assign=if(error||conflict)"attention"else if(approved)"complete"else if(invalidated)"invalidated"else if(imported)"progress"else"not_started",
    quant=if(invalidated)"invalidated"else"not_started",
    results=if(invalidated)"invalidated"else if(approved&&result)"complete"else if(result)"progress"else"not_started")
}
fpq_roi_save_checkpoint <- function(project,pixels,config,provenance,approved,view) {
  id<-fpq_id("roi");paths<-fpq_project_paths(project$root);dir.create(paths$snapshots,recursive=TRUE,showWarnings=FALSE)
  file<-file.path(paths$snapshots,paste0(id,".xlsx"))
  fpq_roi_export(file,fpq_roi_label_pixels(pixels,config),config,utils::modifyList(provenance,list(view_settings=view)),approved)
  record<-list(schema_version="1.0.0",kind="spatial_roi_assignment_only",checkpoint_id=id,
    created_at=fpq_now(),assignment_sha256=fpq_roi_hash(pixels),approved=approved,
    workbook=basename(file),workbook_sha256=fpq_hash_file(file),configuration=config,view_settings=view)
  saved<-fpq_save_configuration(project,"snapshots",id,record)
  fpq_log_event(saved$project,"spatial_roi.checkpoint_saved",details=list(checkpoint_id=id,assignment_sha256=record$assignment_sha256,scope="assignment_only_no_quantification"))
  list(project=saved$project,path=file,record=record)
}

fpq_roi_effective_pitch <- function(geometry,acquisition,fallback=0) {g<-geometry[[acquisition]];if(!is.null(g))g$pitch %||% 0 else fallback}
