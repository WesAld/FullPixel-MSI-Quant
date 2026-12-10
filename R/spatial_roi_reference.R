fpq_roi_read_native_reference <- function(file,sheet=NULL) {
 sheets<-openxlsx::getSheetNames(file)
 native<-grep("^All_Features_(TIC|RAW|RMS|MEDIAN)(_Normalized)?$",sheets,value=TRUE,ignore.case=TRUE)
 if(!length(native))return(NULL)
 if(is.null(sheet)||!sheet%in%native)sheet<-native[1]
 d<-openxlsx::read.xlsx(file,sheet,check.names=FALSE,na.strings=c("NA","NaN"))
 effect<-grep("^log2FC_.+_vs_.+$",names(d),value=TRUE)
 if(length(effect)!=1L||!all(c("ion_mode","target_id","target_mz")%in%names(d)))stop("Native reference lacks an unambiguous full-data fold-change column")
 contrast<-regmatches(effect,regexec("^log2FC_(.+)_vs_(.+)$",effect))[[1]]
 out<-data.frame(feature_id=paste(toupper(d$ion_mode),d$target_id,sep="|"),target_mz=as.numeric(d$target_mz),log2FC=as.numeric(d[[effect]]),ion_mode=toupper(d$ion_mode),stringsAsFactors=FALSE)
 if(anyDuplicated(out$feature_id)||any(!is.finite(out$target_mz)|out$target_mz<=0))stop("Invalid or duplicated native reference identities")
 jk_available<-FALSE
 if("Jackknife_Log2FC"%in%sheets){
  jk<-openxlsx::read.xlsx(file,"Jackknife_Log2FC",check.names=FALSE)
  if(all(c("ion_mode","target_id","target_mz","Direction_Stable")%in%names(jk))){
   ids<-paste(toupper(jk$ion_mode),jk$target_id,sep="|");if(anyDuplicated(ids))stop("Duplicate jackknife feature identities")
   j<-match(out$feature_id,ids);ok<-!is.na(j)
   if(any(abs(out$target_mz[ok]-jk$target_mz[j[ok]])>1e-9))stop("Jackknife/native reference mass mismatch")
   flag<-tolower(as.character(jk$Direction_Stable[j]));out$jackknife_stability<-ifelse(flag%in%c("true","1"),"Stable",ifelse(flag%in%c("false","0"),"Unstable",""))
   if(all(c("N_Jackknife_Valid","N_Jackknife_Requested")%in%names(jk))){valid<-jk$N_Jackknife_Valid[j];requested<-jk$N_Jackknife_Requested[j];out$jackknife_stability[is.na(valid)|is.na(requested)|valid!=requested]<-"Not estimable"}
   jk_available<-TRUE
  }
 }
 list(data=out,native=TRUE,sheet=sheet,normalization=toupper(sub("^All_Features_([^_]+).*$","\\1",sheet)),numerator=contrast[2],reference=contrast[3],effect_column=effect,jackknife_available=jk_available)
}
fpq_roi_reference_server <- function(input,output,session,files,feature_plan,run,getcfg,notify_error) {
 imported<-shiny::reactiveVal(NULL);failure<-shiny::reactiveVal(NULL);confirmation<-shiny::reactiveVal(NULL);last_context<-shiny::reactiveVal(NULL)
 shiny::observeEvent(files$get("independent_file"),{
  f<-files$get("independent_file");imported(NULL);failure(NULL);confirmation(NULL)
  if(is.null(f))return()
  tryCatch({native<-if(fpq_roi_is_xlsx(f$datapath))fpq_roi_read_native_reference(f$datapath)else NULL
   if(!is.null(native)){native$source<-list(name=f$name,sha256=tolower(fpq_hash_file(f$datapath)));imported(native)}else{
    sheets<-if(fpq_roi_is_xlsx(f$datapath))openxlsx::getSheetNames(f$datapath)else"CSV"
    shiny::updateSelectInput(session,"independent_sheet",choices=sheets,selected=sheets[1]);imported(list(native=FALSE,source=list(name=f$name,sha256=tolower(fpq_hash_file(f$datapath))),data=NULL))
   }
  },error=function(e){failure(conditionMessage(e));notify_error(e)})
 },ignoreNULL=FALSE)
 shiny::observeEvent(input$clear_independent,{files$clear("independent_file");imported(NULL);failure(NULL);confirmation(NULL)})
 external<-shiny::reactive({f<-files$get("independent_file");v<-imported();if(is.null(f)||is.null(v)||isTRUE(v$native))return(NULL);sheet<-input$independent_sheet;shiny::req(sheet)
  if(sheet=="CSV")fpq_roi_read_csv_utf8(f$datapath,check.names=FALSE,colClasses="character",na.strings=NULL)else fpq_roi_read_table(f$datapath,sheet)})
 shiny::observe({d<-external();if(is.null(d))return();pick<-function(candidates){x<-intersect(candidates,names(d));if(length(x))x[1]else names(d)[1]}
  shiny::updateSelectInput(session,"independent_id",choices=names(d),selected=pick(c("feature_id","target_id")));shiny::updateSelectInput(session,"independent_mz",choices=names(d),selected=pick(c("target_mz","Experimental m/z")));shiny::updateSelectInput(session,"independent_effect",choices=names(d),selected=pick(c("log2FC",grep("^log2FC_.+_vs_.+$",names(d),value=TRUE))));shiny::updateSelectInput(session,"independent_mode",choices=c("Use registered ion mode"="",setNames(names(d),names(d))),selected=if("ion_mode"%in%names(d))"ion_mode"else"")
 })
 value<-shiny::reactive({v<-imported();if(is.null(v))return(NULL);if(isTRUE(v$native))return(v)
  d<-external();plan<-feature_plan();shiny::req(d,plan,input$independent_id,input$independent_mz,input$independent_effect)
  mode<-unique(plan$ion_mode);ids<-fpq_roi_independent_identities(d,plan,mode,input$independent_id,input$independent_identity_format,input$independent_mode %||% "")
  bad_text<-tolower(trimws(as.character(ids[[input$independent_effect]])));fc<-suppressWarnings(as.numeric(ids[[input$independent_effect]]));if(any(is.na(fc)&!is.na(bad_text)&!bad_text%in%c("","na","nan","undefined","not estimable","non-estimable")))stop("Reference effects must be numerical or explicit non-estimable values")
  v$data<-data.frame(feature_id=as.character(ids[[input$independent_id]]),target_mz=as.numeric(ids[[input$independent_mz]]),log2FC=as.numeric(ids[[input$independent_effect]]),ion_mode=mode)
  if(anyDuplicated(v$data$feature_id)||any(!is.finite(v$data$target_mz)|v$data$target_mz<=0))stop("Invalid external reference identities or masses")
  jk<-intersect(c("jackknife_stability","jackknife_classification"),names(ids));if(length(jk))v$data$jackknife_stability<-as.character(ids[[jk[1]]]);v$sheet<-input$independent_sheet;v$effect_column<-input$independent_effect;v$normalization<-input$independent_normalization;v$numerator<-input$independent_numerator;v$reference<-input$independent_reference;v
 })
 comparisons<-shiny::reactive({r<-run();c<-getcfg();if(!is.null(r)){d<-unique(r$effects[,c("comparison_id","numerator_name","reference_name")]);names(d)<-c("id","numerator","reference");d}else if(length(c$comparisons)){names<-setNames(vapply(c$specimens,function(s)s$name,""),vapply(c$specimens,function(s)s$id,""));data.frame(id=vapply(c$comparisons,function(x)x$id,""),numerator=vapply(c$comparisons,function(x)names[[x$numerator_region_id]],""),reference=vapply(c$comparisons,function(x)names[[x$reference_region_id]],""))}else if(!is.null(r)){d<-unique(r$effects[,c("comparison_id","numerator_name","reference_name")]);names(d)<-c("id","numerator","reference");d}else data.frame(id=character(),numerator=character(),reference=character())})
 shiny::observe({c<-comparisons();shiny::updateSelectInput(session,"reference_comparison",choices=if(nrow(c))setNames(c$id,paste(c$numerator,"versus",c$reference))else character(),selected={old<-shiny::isolate(input$reference_comparison);if(length(old)&&old%in%c$id)old else if(nrow(c))c$id[1]else character()})})
 context<-shiny::reactive({v<-value();c<-comparisons();j<-match(input$reference_comparison,c$id);if(is.null(v)||!length(j)||is.na(j))return(NULL);list(source=v$source,comparison=lapply(c[j,,drop=FALSE],unname),reference_definition=list(sheet=v$sheet,effect_column=v$effect_column,identity_format=if(v$native)"native"else input$independent_identity_format,id_column=if(v$native)"feature_id"else input$independent_id,mz_column=if(v$native)"target_mz"else input$independent_mz,mode_column=if(v$native)"ion_mode"else input$independent_mode),normalization=if(is.null(run()))input$quant_normalization else run()$manifest$job$ui_settings$normalization %||% "TIC",independent_normalization=v$normalization,numerator=v$numerator,reference=v$reference)})
 shiny::observe({ctx<-tryCatch(context(),error=function(e)NULL);if(!identical(ctx,shiny::isolate(last_context()))){last_context(ctx);confirmation(NULL);shiny::updateCheckboxInput(session,"independent_direction",value=FALSE)}})
 shiny::observeEvent(input$independent_direction,{if(isTRUE(input$independent_direction))confirmation(context())else confirmation(NULL)})
 output$reference_direction_text<-shiny::renderText({v<-value();ctx<-context();if(is.null(v))return("No independent reference supplied; correspondence will be omitted.");if(is.null(ctx))return("Configure a spatial comparison before confirming reference direction.");paste0("Independent: ",v$numerator," / ",v$reference," (",v$normalization,"). Spatial: ",ctx$comparison$numerator," / ",ctx$comparison$reference," (",ctx$normalization,"). Confirm the same numerator and reference identities; labels may differ only when you explicitly verify their equivalence.")})
 validation<-function(v,features,mode){d<-v$data[v$data$ion_mode==mode,,drop=FALSE];if(!nrow(d))stop("The independent reference contains no records for the selected ion mode");if(anyDuplicated(d$feature_id))stop("Duplicate independent feature identities");j<-match(features$feature_id,d$feature_id);ok<-!is.na(j);if(any(abs(features$target_mz[ok]-d$target_mz[j[ok]])>1e-9))stop("Independent feature-ID / target-mass mismatch");list(data=d,matched=sum(ok),unmatched=sum(!ok))}
 output$independent_import_status<-shiny::renderUI({if(!is.null(failure()))return(htmltools::tags$p(class="roi-conflict error",failure()));tryCatch({v<-value();if(is.null(v))return(htmltools::tags$p("No reference selected"));plan<-feature_plan();match<-if(is.null(plan))NULL else validation(v,plan,unique(plan$ion_mode));htmltools::tags$div(class="roi-information",htmltools::tags$strong(if(v$native)"Native quantitative reference recognized"else"External quantitative reference mapped"),htmltools::tags$p(paste(v$source$name,"\u2014",nrow(v$data),"records; normalization",v$normalization)),htmltools::tags$p(paste("Stored full-data effect:",v$effect_column,"in",v$sheet)),if(!is.null(match))htmltools::tags$p(paste(match$matched,"matched;",match$unmatched,"unmatched selected features retained")),htmltools::tags$p(if("jackknife_stability"%in%names(v$data))"Original jackknife classifications available"else"No verified jackknife classifications supplied"))},error=function(e)htmltools::tags$p(class="roi-conflict error",conditionMessage(e)))})
 for_run<-function(r){if(is.null(files$get("independent_file")))return(NULL);if(!is.null(failure()))stop(failure());v<-value();f<-files$get("independent_file");if(!identical(tolower(fpq_hash_file(f$datapath)),v$source$sha256))stop("The reference file changed on disk; import and confirm it again");if(is.null(v)||is.null(confirmation())||!identical(confirmation(),context()))stop("Confirm independent comparison direction in Quantification before exporting Correspondence")
  if(any(!nzchar(trimws(c(v$normalization,v$numerator,v$reference)))))stop("Set the independent normalization and numerator/reference labels in Import data before confirming direction")
  norm<-r$manifest$job$ui_settings$normalization %||% "TIC";if(!identical(v$normalization,norm))stop("Independent and spatial normalization methods differ")
  matched<-validation(v,transform(r$features,target_mz=as.numeric(target_mz)),r$manifest$job$extraction$ion_mode)
  v$data<-matched$data;v$confirmed<-TRUE;v$comparison_id<-input$reference_comparison;v$validation<-matched[setdiff(names(matched),"data")];v
 }
 list(for_run=for_run,value=value,source=imported,confirmed=confirmation)
}
