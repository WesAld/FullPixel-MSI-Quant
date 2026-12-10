# Registered target selection only; no new feature detection or annotation.
fpq_roi_feature_options <- function() c(
 "All annotated molecular features"="annotated",
 "All imported MZmine features, including unannotated features"="all_imported")

fpq_roi_validate_feature_option <- function(selection) {
 if(length(selection)!=1L||is.na(selection)||!selection%in%unname(fpq_roi_feature_options()))
   stop("Choose annotated or all_imported; no custom target-list mode is supported")
 selection
}

fpq_roi_feature_catalog <- function(registrations, mode, annotation_metadata=NULL) {
 mode<-toupper(mode);registration<-registrations[[mode]]
 if(is.null(registration)||!identical(registration$status,"PASS"))
   stop("Confirm the registered MZmine feature list and column mapping for this ion mode")
 file<-registration$path
 if(!file.exists(file))stop("Registered MZmine feature list is unavailable")
 hash<-fpq_hash_file(file)
 if(!is.null(registration$sha256)&&toupper(registration$sha256)!=hash)stop("Registered MZmine source changed; re-register it explicitly")
 d<-fpq_roi_read_csv_utf8(file,check.names=FALSE,colClasses="character",na.strings=NULL)
 id<-registration$mappings$feature_id;mz<-registration$mappings$mz
 if(!all(c(id,mz)%in%names(d))||!nrow(d))stop("Registered feature ID/mass mapping is incomplete")
 original<-d[[id]];mass<-suppressWarnings(as.numeric(d[[mz]]))
 if(anyNA(original)||any(!nzchar(trimws(original)))||anyDuplicated(original))stop("Empty or duplicate original MZmine feature IDs")
 if(any(!is.finite(mass)|mass<=0))stop("Invalid registered experimental m/z")
 # Match the existing scientific-core target IDs: assign on the complete list,
 # before any annotation filtering. Original MZmine identifiers remain separate.
 target_id<-sprintf("MZ_%06d",seq_len(nrow(d)))
 first_column<-function(candidates){x<-candidates[!is.na(candidates)&nzchar(candidates)];x<-x[x%in%names(d)];if(length(x))d[[x[1]]]else rep("",nrow(d))}
 name<-first_column(c("preferred_annotation:compound_name",registration$mappings$annotation,"annotation_name"))
 adduct<-first_column(c("preferred_annotation:adduct",registration$mappings$adduct,"annotation_adduct"))
 formula<-first_column(c("preferred_annotation:mol_formula",registration$mappings$formula,"annotation_formula"))
 flag_column<-c(registration$mappings$annotation_status,"annotation_status","is_annotated")
 flag_column<-flag_column[flag_column%in%names(d)]
 rule<-"Existing preferred molecular annotation name is present"
 if(length(flag_column)) {
   status<-tolower(trimws(d[[flag_column[1]]]))
   yes<-status%in%c("annotated","putatively annotated","true","1","yes")
   no<-status%in%c("unannotated","not annotated","false","0","no","")
   if(any(!yes&!no))stop("Unrecognized registered annotation status; review the mapping")
   annotated<-yes;rule<-paste("Existing annotation-status field:",flag_column[1])
 }else annotated<-!is.na(name)&nzchar(trimws(name))
 out<-data.frame(feature_id=paste(mode,target_id,sep="|"),target_id=target_id,
   original_feature_id=original,mzmine_row_id=original,target_mz=mass,ion_mode=mode,
   annotation_name=name,annotation_adduct=adduct,annotation_formula=formula,
   is_annotated=annotated,annotation_status=ifelse(annotated,"Annotated","Unannotated"),
   source_row=seq_len(nrow(d))+1L,stringsAsFactors=FALSE,check.names=FALSE)
 # Optional authoritative annotation metadata enriches exact known identities,
 # not nearest-mass guesses. It is not a third feature-selection mode.
 if(!is.null(annotation_metadata)) {
   m<-as.data.frame(annotation_metadata,stringsAsFactors=FALSE)
   if(!all(c("feature_id","target_mz")%in%names(m))||anyDuplicated(m$feature_id))stop("Ambiguous annotation metadata")
   j<-match(m$feature_id,out$feature_id)
   if(anyNA(j)||any(abs(as.numeric(m$target_mz)-out$target_mz[j])>1e-9))stop("Annotation metadata identity/mass mismatch")
   for(k in intersect(c("annotation_name","annotation_adduct","annotation_formula"),names(m)))out[j,k]<-as.character(m[[k]])
   out$is_annotated[j]<-TRUE;out$annotation_status[j]<-"Annotated"
 }
 # Preserve every additional original column, including metadata for unnamed rows.
 for(k in setdiff(names(d),names(out)))out[[k]]<-d[[k]]
 out$display_label<-ifelse(nzchar(trimws(out$annotation_name)),out$annotation_name,
   paste0(out$feature_id," \u2014 m/z ",format(out$target_mz,digits=15,trim=TRUE)))
 attr(out,"registered_source")<-list(path=normalizePath(file,winslash="/"),sha256=hash,
   ion_mode=mode,annotation_rule=rule,feature_identity_rule="Complete registered row ordinal before filtering; original_feature_id retained")
 out
}

fpq_roi_select_features <- function(catalog,selection) {
 selection<-fpq_roi_validate_feature_option(selection)
 if(!all(c("feature_id","target_mz","is_annotated")%in%names(catalog)))stop("Incomplete registered feature catalog")
 selected<-if(selection=="annotated")catalog[catalog$is_annotated,,drop=FALSE]else catalog
 attr(selected,"selection")<-list(option=selection,available=nrow(catalog),
   annotated=sum(catalog$is_annotated),selected=nrow(selected),
   source=attr(catalog,"registered_source"),
   selected_identity_sha256=digest::digest(paste(selected$feature_id,collapse="\n"),algo="sha256",serialize=FALSE))
 selected
}

fpq_roi_export_feature_plan <- function(registrations,mode,selection,output_csv) {
 if(file.exists(output_csv)||file.exists(paste0(output_csv,".json")))stop("Feature plan output already exists")
 catalog<-fpq_roi_feature_catalog(registrations,mode)
 selected<-fpq_roi_select_features(catalog,selection)
 # Complete catalog supports auditable available/selected counts in both workers.
 encoded<-catalog;encoded$target_mz<-sprintf("%.17g",catalog$target_mz)
 fpq_roi_write_csv_utf8(encoded,output_csv,row.names=FALSE,na="")
 meta<-attr(selected,"selection");meta$catalog_sha256<-fpq_hash_file(output_csv)
 fpq_atomic_write_json(meta,paste0(output_csv,".json"))
 list(catalog=catalog,selected=selected,metadata=meta,path=output_csv)
}

fpq_roi_extract_registered_arrays <- function(registrations,mode,selection,raw_inputs,
 output_directory,python="python",repository_root=fpq_repo_root()) {
 fpq_roi_validate_feature_option(selection)
 if(dir.exists(output_directory)||file.exists(output_directory))stop("Extraction output exists")
 request_directory<-paste0(output_directory,".request")
 if(dir.exists(request_directory)||file.exists(request_directory))stop("Extraction request directory exists")
 dir.create(request_directory,recursive=TRUE)
 catalog_path<-file.path(request_directory,"Registered_MZmine_Features.csv")
 plan<-fpq_roi_export_feature_plan(registrations,mode,selection,catalog_path)
 if(!nrow(plan$selected))stop("No registered features selected")
 for(k in c("imzml","ibd"))if(is.null(raw_inputs[[k]]$path)||is.null(raw_inputs[[k]]$sha256))stop("Registered original imzML/IBD paths and hashes required")
 job<-list(schema_version="1.0.0",source_kind="original_stored_centroids",
   ion_mode=mode,feature_selection=selection,tolerance_ppm=10,
   registered_catalog=list(path=normalizePath(catalog_path,winslash="/"),sha256=tolower(fpq_hash_file(catalog_path))),
   imzml=raw_inputs$imzml,ibd=raw_inputs$ibd,
   registered_mzmine_source=plan$metadata$source)
 job_path<-file.path(request_directory,"Extraction_Job.json");fpq_atomic_write_json(job,job_path)
 processx::run(python,c(file.path(repository_root,"tools/spatial_roi_registered_extraction.py"),
   "--job",normalizePath(job_path,winslash="/"),"--output",normalizePath(output_directory,winslash="/",mustWork=FALSE)),error_on_status=TRUE)
 list(path=output_directory,selection=plan$metadata,
   manifest=jsonlite::read_json(file.path(output_directory,"Run_Manifest.json")))
}
