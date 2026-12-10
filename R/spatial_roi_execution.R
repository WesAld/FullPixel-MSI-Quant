# GUI orchestration and presentation only. Scientific kernels remain isolated.
fpq_roi_run_record <- function(path)list(path=normalizePath(path,winslash="/",mustWork=TRUE),sha256=tolower(fpq_hash_file(path)))

fpq_roi_workbook_dimension <- function(wb,index,data) {
 # openxlsx defaults this optional OOXML field to A1 even for complete tables.
 # Record the true used rectangle for streaming/read-only spreadsheet consumers.
 wb$worksheets[[index]]$dimension<-sprintf('<dimension ref="A1:%s%d"/>',openxlsx::int2col(ncol(data)),nrow(data)+1L)
 invisible(wb)
}

fpq_roi_check_comparisons <- function(pixels,config,comparisons) {
 p<-fpq_roi_label_pixels(pixels,config);ids<-unique(p$region_id[p$assignment_status=="assigned"])
 if(!length(comparisons))stop("Add at least one explicit numerator/reference comparison")
 for(c in comparisons)if(identical(c$numerator_region_id,c$reference_region_id)||!all(c(c$numerator_region_id,c$reference_region_id)%in%ids))
   stop("Comparisons must use two distinct specimen regions with assigned pixels. Review empty or unassigned specimens before extraction.")
 invisible(TRUE)
}

fpq_roi_read_results <- function(path) {
 manifest<-jsonlite::read_json(file.path(path,"Run_Manifest.json"))
 progress<-jsonlite::read_json(file.path(path,"Progress.json"))
 if(!identical(progress$status,"complete"))stop("Only completed regional runs can be restored")
 hashes<-manifest$regional$output_sha256
 for(k in names(hashes))if(tolower(fpq_hash_file(file.path(path,"Results",k)))!=hashes[[k]])stop("Result checksum mismatch: ",k)
 definitions<-manifest$job$regional$assignments
 for(v in definitions)for(k in c("csv","sidecar"))if(tolower(fpq_hash_file(v[[k]]$path))!=v[[k]]$sha256)stop("Archived region input checksum mismatch")
 catalog<-manifest$job$extraction$registered_catalog
 if(tolower(fpq_hash_file(catalog$path))!=catalog$sha256)stop("Archived registered catalog checksum mismatch")
 definition_info<-lapply(definitions,function(v)fpq_roi_definition_info(v,manifest$job$regional$acquisition_id));names(definition_info)<-vapply(definitions,function(v)v$id,"")
 specimens<-lapply(definitions,function(v){meta<-jsonlite::read_json(v$sidecar$path);meta$config$acquisitions[[manifest$job$regional$acquisition_id]]$specimens %||% list()})
 names(specimens)<-vapply(definitions,function(v)v$id,"")
 read<-function(n)fpq_roi_read_csv_utf8(file.path(path,"Results",n),check.names=FALSE,stringsAsFactors=FALSE,
      colClasses=c(feature_id="character",original_feature_id="character"),na.strings=c("NA","NaN"))
 list(path=normalizePath(path,winslash="/"),manifest=manifest,definition_info=definition_info,
      intensities=read("Regional_Molecular_Intensities.csv"),effects=read("Regional_Fold_Changes.csv"),
      features=fpq_roi_read_csv_utf8(file.path(path,"Results","Selected_Feature_Metadata.csv"),colClasses="character",check.names=FALSE,na.strings=NULL),specimens=specimens)
}

fpq_roi_correspondence <- function(spatial,independent,id_column,mz_column,effect_column,confirmed_direction=FALSE) {
 if(!isTRUE(confirmed_direction))stop("Confirm that independent fold changes use the same numerator/reference direction")
 if(!all(c(id_column,mz_column,effect_column)%in%names(independent)))stop("Map the independent feature ID, measured m/z and log2FC columns")
 ids<-as.character(independent[[id_column]])
 if(anyNA(ids)||any(!nzchar(ids))||anyDuplicated(ids))stop("Independent feature IDs must be unique and nonempty; select one analysis/mode/comparison")
 mz<-suppressWarnings(as.numeric(independent[[mz_column]]));fc<-suppressWarnings(as.numeric(independent[[effect_column]]))
 if(any(!is.finite(mz)|mz<=0))stop("Independent target masses must be finite and positive")
 effect_text<-tolower(trimws(as.character(independent[[effect_column]])))
 if(any(is.na(fc)&!is.na(effect_text)&!effect_text%in%c("","na","nan","n/a","not estimable","non-estimable","undefined")))
   stop("The selected independent effect column must contain numerical log2 fold changes or explicit missing/non-estimable values")
 j<-match(spatial$feature_id,ids);matched<-!is.na(j)
 if(any(abs(spatial$target_mz[matched]-mz[j[matched]])>1e-9))stop("Matched feature ID has a different registered target mass; no nearest-mass substitution is allowed")
 out<-spatial;out$independent_log2FC<-fc[j];out$independent_identity_match<-matched
 finite<-is.finite(out$log2FC)&is.finite(out$independent_log2FC)
 out$directional_correspondence<-ifelse(!matched,"No exact feature-ID match",ifelse(!finite,"Non-estimable comparison",ifelse(sign(out$log2FC)==sign(out$independent_log2FC),"Same direction","Different direction")))
 out$log2FC_difference<-out$log2FC-out$independent_log2FC
 out
}

fpq_roi_independent_identities <- function(d,catalog,mode,id_column,format="canonical",mode_column="") {
 if(!id_column%in%names(d))stop("Select an independent feature-ID column")
 if(nzchar(mode_column)){
  if(!mode_column%in%names(d))stop("Unknown independent ion-mode column")
  values<-toupper(trimws(as.character(d[[mode_column]])))
  values[values%in%c("POSITIVE","POSITIVE-ION","+")]<-"POS"
  values[values%in%c("NEGATIVE","NEGATIVE-ION","-")]<-"NEG"
  d<-d[values==mode,,drop=FALSE]
 }
 ids<-as.character(d[[id_column]])
 if(format=="target")ids<-paste(mode,ids,sep="|")else if(format=="original"){
  if(anyDuplicated(catalog$original_feature_id))stop("Ambiguous registered original MZmine identities")
  j<-match(ids,catalog$original_feature_id);ids<-ifelse(is.na(j),paste0(mode,"|UNMATCHED_ORIGINAL:",ids),catalog$feature_id[j])
 }else if(format!="canonical")stop("Unknown independent identity format")
 d[[id_column]]<-ids;d
}

fpq_roi_execution_server <- function(input,output,session,context) {
 with(context,{
  run_origin<-shiny::reactiveVal("none");
  run<-shiny::reactiveVal(NULL);proc<-shiny::reactiveVal(NULL);runpath<-shiny::reactiveVal(NULL)
  runstate<-shiny::reactiveVal(list(status="not_started",fraction=0,message="No regional run started"))
  variants<-shiny::reactiveVal(list());independent<-shiny::reactiveVal(NULL);independent_source<-shiny::reactiveVal(NULL)
  notify_error<-function(e)shiny::showNotification(conditionMessage(e),type="error",duration=15)
  guard<-function(expr)tryCatch(force(expr),error=notify_error)
  live<-function(){p<-proc();!is.null(p)&&p$is_alive()}
  settings<-function()list(acquisition=current(),assignment=if(is.null(result()))NULL else fpq_roi_hash(result()[result()$acquisition_id==current(),,drop=FALSE]),
      selection=input$feature_selection,mode=input$feature_ion_mode,normalization=input$quant_normalization,
      comparisons=getcfg()$comparisons %||% list())
  stale<-shiny::reactive({r<-run();!is.null(r)&&!is.null(result())&&!identical(r$manifest$job$ui_settings,settings())})
  output$variant_add_action<-shiny::renderUI({
    ready<-!is.null(files$get("variant_assignment"))&&(tolower(tools::file_ext(files$get("variant_assignment")$name))=="xlsx"||!is.null(files$get("variant_sidecar")))
    b<-shiny::actionButton(session$ns("add_variant"),if(ready)"Verify and retain definition"else"Upload assignment and matching sidecar first")
    if(!ready)b$attribs$disabled<-"disabled";b
  })
  shiny::observeEvent(input$add_variant,guard({
    shiny::req(files$get("variant_assignment"),map());p<-files$get("variant_assignment")$datapath
    if(!fpq_roi_is_xlsx(p)){
      shiny::req(files$get("variant_sidecar"));p<-tempfile("variant-",tmpdir=work,fileext=".csv")
      file.copy(files$get("variant_assignment")$datapath,p);file.copy(files$get("variant_sidecar")$datapath,paste0(p,".roi.json"))
    }
    original_map<-map();original_map<-original_map[original_map$acquisition_id==current(),,drop=FALSE]
    v<-fpq_roi_replay(p,original_map,TRUE);fpq_roi_check_labels(v$pixels,v$config)
    key<-paste0("saved_",substr(fpq_roi_hash(v$pixels),1,12));all<-variants()
    all[[key]]<-list(path=p,pixels=v$pixels,config=v$config,approved=v$approved,id=key,label=tools::file_path_sans_ext(files$get("variant_assignment")$name))
    variants(all);shiny::showNotification("Separate region definition verified and retained; active membership unchanged")
  }))
  shiny::observeEvent(input$clear_variants,variants(list()))
  output$variant_list<-shiny::renderUI({htmltools::tags$ul(lapply(variants(),function(v)htmltools::tags$li(paste(v$id,if(v$approved)"approved"else"draft sensitivity",sum(v$pixels$assignment_status=="assigned"),"assigned pixels"))))})
  shiny::observeEvent(input$run_quantification,guard({
    require_integrity();if(live())stop("A regional job is already running")
    if(!isTRUE(approved()))stop("Approve specimen assignments before quantification")
    shiny::req(result(),feature_plan());if(!nrow(feature_plan()))stop("No registered features selected")
    if(!length(getcfg()$comparisons))stop("Add at least one explicit numerator/reference comparison")
    p<-result();p<-p[p$acquisition_id==current(),,drop=FALSE];fpq_roi_check_comparisons(p,cfg(),getcfg()$comparisons)
    if(!nzchar(input$imzml_path %||% "")||!nzchar(input$ibd_path %||% ""))stop("Register the original imzML and IBD files in Import data")
    pr<-provenance();if(is.null(pr$imzml_sha256)||is.null(pr$ibd_sha256))stop("Register original spectra (not only a coordinate CSV) before extracting intensities")
    base<-trimws(input$run_directory %||% "")
    if(!nzchar(base)){p<-project();base<-if(is.null(p))file.path(path.expand("~"),"FullPixel_Spatial_ROI_Runs")else file.path(p$root,"Spatial_ROI_Runs")}
    dir.create(base,recursive=TRUE,showWarnings=FALSE);id<-paste0(format(Sys.time(),"%Y%m%d_%H%M%S"),"_",substr(digest::digest(paste(Sys.time(),runif(1)),algo="sha256"),1,8));request<-file.path(base,paste0(id,"_request"));dest<-file.path(base,id)
    if(dir.exists(request)||dir.exists(dest))stop("Run identifier already exists")
    dir.create(request)
    plan<-fpq_roi_export_feature_plan(feature_registrations(),input$feature_ion_mode,input$feature_selection,file.path(request,"Registered_MZmine_Features.csv"))
    p<-result();p<-p[p$acquisition_id==current(),,drop=FALSE]
    active<-list(id="Active_Approved_Regions",pixels=p,config=cfg(),approved=TRUE)
    definitions<-c(list(active),if(isTRUE(input$include_variants))unname(variants())else list())
    jobs<-lapply(seq_along(definitions),function(i){v<-definitions[[i]];csv<-file.path(request,paste0("Regions_",i,".csv"));fpq_roi_export(csv,fpq_roi_label_pixels(v$pixels,v$config),v$config,provenance(),v$approved)
      list(id=v$id,label=v$label %||% "Active approved regions",csv=fpq_roi_run_record(csv),sidecar=fpq_roi_run_record(paste0(csv,".roi.json")),canonical_assignment_sha256=fpq_roi_hash(v$pixels))})
    job<-list(schema_version="1.0.0",ui_settings=settings(),input_context=list(provenance=provenance(),geometry=geometry()),
      extraction=list(schema_version="1.0.0",source_kind="original_stored_centroids",ion_mode=input$feature_ion_mode,
        feature_selection=input$feature_selection,tolerance_ppm=10,registered_catalog=fpq_roi_run_record(plan$path),
        imzml=list(path=normalizePath(input$imzml_path,winslash="/",mustWork=TRUE),sha256=pr$imzml_sha256),
        ibd=list(path=normalizePath(input$ibd_path,winslash="/",mustWork=TRUE),sha256=pr$ibd_sha256),registered_mzmine_source=plan$metadata$source),
      regional=list(schema_version="1.0.0",array_index_contract="original_spectrum_ordinal_zero_based",acquisition_id=current(),ion_mode=input$feature_ion_mode,
        expected_feature_count=nrow(plan$selected),feature_selection=input$feature_selection,targets=fpq_roi_run_record(plan$path),assignments=jobs,
        comparisons=getcfg()$comparisons,allow_unapproved_sensitivity=isTRUE(input$allow_sensitivity)),
      scientific_status="Descriptive spatial-acquisition results. Saved sensitivity definitions remain separate. No automatic manuscript replacement.")
    jp<-file.path(request,"GUI_Job.json");fpq_atomic_write_json(job,jp)
    process<-processx::process$new(input$python,c(file.path(repository_root,"tools/spatial_roi_pipeline.py"),"--job",normalizePath(jp,winslash="/"),"--output",normalizePath(dest,winslash="/",mustWork=FALSE)),
      stdout=file.path(request,"Execution.log"),stderr=file.path(request,"Errors.log"),cleanup=FALSE,cleanup_tree=FALSE)
    run_origin("new");run(NULL);runpath(dest);proc(process);runstate(list(status="running",fraction=0,message="Starting isolated regional job"))
    message(paste("Regional job started:",dest));shiny::updateRadioButtons(session,"stage",selected="quant")
  }))
  shiny::observe({shiny::invalidateLater(750,session);p<-proc();if(is.null(p))return();dest<-runpath();f<-file.path(dest,"Progress.json")
    if(file.exists(f)){s<-tryCatch(suppressWarnings(jsonlite::read_json(f)),error=function(e)NULL);if(!is.null(s))runstate(s)}
    if(!p$is_alive()){
      if(identical(runstate()$status,"complete")&&file.exists(file.path(dest,"Run_Manifest.json"))){
        tryCatch({r<-fpq_roi_read_results(dest);run(r);message("Regional quantification complete. Results preserve the frozen run settings.");shiny::updateRadioButtons(session,"stage",selected="results")},error=function(e){runstate(list(status="failed",fraction=0,message=conditionMessage(e)));notify_error(e)})
      }else if(!identical(runstate()$status,"cancelled"))runstate(list(status="failed",fraction=0,message=if(file.exists(file.path(dest,"Failure.txt")))paste(readLines(file.path(dest,"Failure.txt"),warn=FALSE),collapse="\n")else paste("Worker exited",p$get_exit_status(),"; inspect execution log")))
      proc(NULL)
    }
  })
  shiny::observeEvent(input$cancel_quantification,{
    p<-proc();if(!is.null(p)&&p$is_alive()){p$kill_tree();proc(NULL);s<-list(status="cancelled",fraction=0,message="Run cancelled; partial files retained, no completed results promoted");runstate(s);if(dir.exists(runpath()))fpq_atomic_write_json(s,file.path(runpath(),"Progress.json"))}
  })
  shiny::observeEvent(input$restore_run,guard({if(live())stop("Wait for the running job before restoring another run");r<-fpq_roi_read_results(trimws(input$restore_directory));run_origin("restored");run(r);runpath(r$path);runstate(list(status="complete",fraction=1,message="Completed run restored and output checksums verified"));shiny::updateRadioButtons(session,"stage",selected="results")}))
  output$execution_status<-shiny::renderUI({s<-runstate();htmltools::tags$div(class="roi-information",htmltools::tags$strong(s$message),htmltools::tags$progress(value=s$fraction %||% 0,max=1,style="width:100%;margin-top:12px"),htmltools::tags$p(paste("Status:",s$status)),if(!is.null(runpath()))htmltools::tags$small(runpath()))})
  output$run_quantification_action<-shiny::renderUI({b<-shiny::actionButton(session$ns("run_quantification"),"Execute regional quantification",class="btn-primary roi-approve");if(!integrity_ok()||!approved())b$attribs$disabled<-"disabled";b})
  output$quantification_status<-shiny::renderUI({htmltools::tags$div(class="roi-information",htmltools::tags$strong(if(approved())"Assignment approved"else"Assignment approval required"),htmltools::tags$p("Fixed validated extraction: summed original centroids within \u00b110 ppm. Full-spectrum TIC is retained independently of the selected targets; one division only. RAW and TIC summaries are both preserved. No additional feature detection or pixel filtering."))})
  shiny::observe({r<-run();if(is.null(r))return();f<-r$features;labels<-paste0(f$display_label," [",f$feature_id,"]");shiny::updateSelectizeInput(session,"result_feature",choices=setNames(f$feature_id,labels),selected=f$feature_id[1],server=TRUE)
    variants<-r$manifest$job$regional$assignments;choices<-setNames(vapply(variants,function(v)v$id,""),vapply(r$definition_info,function(v)v$label,""));shiny::updateSelectInput(session,"result_variant",choices=choices)
    comparisons<-unique(r$effects[,c("comparison_id","numerator_name","reference_name")]);shiny::updateSelectInput(session,"result_comparison",choices=setNames(comparisons$comparison_id,paste(comparisons$numerator_name,"versus",comparisons$reference_name)))
    shiny::updateSelectInput(session,"result_normalization",selected=r$manifest$job$ui_settings$normalization %||% "TIC")
  })
  selected_intensities<-shiny::reactive({r<-run();shiny::req(r);d<-r$intensities;d[d$variant==input$result_variant&d$normalization==(input$result_normalization %||% "TIC"),,drop=FALSE]})
  selected_effects<-shiny::reactive({r<-run();shiny::req(r);d<-r$effects;d[d$variant==input$result_variant&d$normalization==(input$result_normalization %||% "TIC")&d$comparison_id==input$result_comparison,,drop=FALSE]})
  selected_definition<-shiny::reactive({shiny::req(run(),input$result_variant);run()$definition_info[[input$result_variant]]})
  definition_ui<-function(){v<-selected_definition();htmltools::tags$div(class="roi-information",htmltools::tags$strong(paste("Displayed result definition:",v$label)),htmltools::tags$p(paste("Immutable run variant:",v$id,"\u00b7 archived technical approval:",v$archived_approval,"\u00b7 current scientific acceptance is not granted by restoring a run.")),htmltools::tags$p("Results follow this definition only. Restoring results does not replace or approve the current assignment; candidate definitions remain candidates until explicitly accepted."),htmltools::tags$small(paste("Membership SHA-256:",v$hash)),htmltools::tags$br(),htmltools::tags$small(paste("Archived source:",v$csv)),htmltools::tags$br(),htmltools::tags$small(paste("CSV SHA-256:",v$csv_sha256)))}
  output$result_definition<-shiny::renderUI(definition_ui())
  output$run_summary<-shiny::renderUI({r<-run();if(is.null(r))return(htmltools::tags$p("Execute a job or restore a completed regional run."));htmltools::tags$div(class="roi-information",htmltools::tags$h4(if(run_origin()=="restored")"Restored completed run \u2014 independent of current input session"else"Completed run from this session"),definition_ui(),htmltools::tags$strong(paste(r$manifest$regional$features,"features \u00b7",format(r$manifest$regional$original_pixels,big.mark=","),"original spectra")),htmltools::tags$p("Arithmetic means include valid zero-intensity pixels. Detection frequency means positive extracted intensity / valid regional pixels; it is not original MZmine detection or proof of molecular identity."),if(stale())htmltools::tags$p(class="roi-conflict error","Current input settings differ from this immutable completed run. The displayed results have not been recalculated."),htmltools::tags$small(r$path))})
  output$results_approval<-shiny::renderUI(definition_ui())
  output$results_configuration<-shiny::renderText(jsonlite::toJSON(selected_definition()$config,auto_unbox=TRUE,pretty=TRUE))
  output$counts<-shiny::renderTable({v<-selected_definition();data.frame(Specimen=names(v$counts),Pixels=unlist(v$counts),row.names=NULL)})
  output$regional_table<-DT::renderDT({shiny::req(run());DT::datatable(fpq_roi_readable_table(selected_intensities()),rownames=FALSE,filter="top",options=list(pageLength=10,scrollX=TRUE))})
  output$effect_table<-DT::renderDT({shiny::req(run());DT::datatable(fpq_roi_readable_table(selected_effects()),rownames=FALSE,filter="top",options=list(pageLength=10,scrollX=TRUE))})
  draw<-function(kind){
    if(kind=="correspondence"){
      d<-correspondence();ok<-d$independent_identity_match&is.finite(d$log2FC)&is.finite(d$independent_log2FC)
      if(!any(ok)){graphics::plot.new();graphics::text(.5,.5,"No finite exact-ID matches; all features retained in table");return()}
      x<-d$independent_log2FC[ok];y<-d$log2FC[ok];lim<-max(abs(c(x,y)),.5)*1.08
      graphics::par(pty="s",mar=c(5,5,5,1));classes<-d$descriptive_effect_class[ok];h<-input$highlight_column %||% ""
      if(nzchar(h)&&h%in%names(d))classes<-as.character(d[[h]][ok]);classes[is.na(classes)|!nzchar(classes)]<-"Metadata unavailable"
      lev<-sort(unique(classes));pal<-setNames(grDevices::hcl.colors(length(lev),"Dark 3"),lev)
      graphics::plot(x,y,xlim=c(-lim,lim),ylim=c(-lim,lim),asp=1,xaxs="i",yaxs="i",pch=16,col=grDevices::adjustcolor(pal[classes],alpha.f=.75),xlab="Independent quantitative log\u2082FC",ylab="Spatial regional log\u2082FC",main="Descriptive spatial\u2013quantitative correspondence")
      graphics::abline(h=0,v=0,col="#999999",lwd=.8);graphics::abline(0,1,lty=2,col="black")
      same<-sum(d$directional_correspondence[ok]=="Same direction");graphics::mtext(sprintf("%s | finite matched n=%d | agreement %d/%d (%.1f%%)",paste(selected_definition()$clusters,collapse="+"),sum(ok),same,sum(ok),100*same/sum(ok)),side=3,line=.3,cex=.75)
      metrics<-fpq_roi_correspondence_summary(d);graphics::mtext(paste0("Pearson r = ",metrics$Value[metrics$Metric=="Pearson r \u2014 all finite matched"]," | Spearman \u03c1 = ",metrics$Value[metrics$Metric=="Spearman \u03c1 \u2014 all finite matched"]," | weak threshold log\u2082(1.2)"),side=3,line=1.3,cex=.65)
      graphics::legend("topleft",legend=lev,col=pal,pch=16,bty="n",cex=.65);return()
    }
    d<-selected_intensities();d<-d[d$feature_id==input$result_feature&d$region_role=="specimen",,drop=FALSE]
    if(!nrow(d)){graphics::plot.new();return()}
    graphics::par(mar=c(5,5,3,1));v<-if(kind=="detection")d$positive_percent else d$arithmetic_mean
    s<-run()$specimens[[input$result_variant]];colors<-setNames(vapply(s,function(x)x$color,""),vapply(s,function(x)x$id,""));col<-unname(colors[d$region_id]);col[is.na(col)]<-"#3E82B9"
    graphics::barplot(v,names.arg=d$specimen_name,col=col,ylab=if(kind=="detection")"Positive pixels / valid regional pixels (%)"else paste(input$result_normalization,"arithmetic regional mean"),main=input$result_feature,ylim=if(kind=="detection")c(0,100)else NULL)
  }
  output$intensity_plot<-shiny::renderPlot({shiny::req(run(),input$result_feature);draw("intensity")},res=110)
  output$detection_plot<-shiny::renderPlot({shiny::req(run(),input$result_feature);draw("detection")},res=110)
  output$feature_effect<-shiny::renderTable({shiny::req(run(),input$result_feature);d<-selected_effects();fpq_roi_readable_table(d[d$feature_id==input$result_feature,c("numerator_name","reference_name","numerator_mean","reference_mean","log2FC","estimability"),drop=FALSE])},digits=8)
  highlight<-shiny::reactiveVal(NULL)
  shiny::observeEvent(input$highlight_metadata,guard({highlight(NULL);shiny::updateSelectInput(session,"highlight_column",choices=c("Direction / weak-effect classes"=""));h<-fpq_roi_read_csv_utf8(input$highlight_metadata$datapath,colClasses="character",check.names=FALSE,na.strings=NULL);if(!"feature_id"%in%names(h)||anyNA(h$feature_id)||any(!nzchar(h$feature_id))||anyDuplicated(h$feature_id))stop("Highlight metadata requires unique nonempty canonical feature_id values");if(any(grepl("^metadata: ",names(h))))stop("Metadata column names must not start with metadata: ");highlight(h);keys<-paste0("metadata: ",setdiff(names(h),"feature_id"));shiny::updateSelectInput(session,"highlight_column",choices=c("Direction / weak-effect classes"="",setNames(keys,sub("^metadata: ","",keys))))}))
  correspondence<-shiny::reactive({shiny::req(run(),independent(),isTRUE(input$independent_direction));r<-run();catalog<-fpq_roi_read_csv_utf8(r$manifest$job$extraction$registered_catalog$path,colClasses="character",check.names=FALSE,na.strings=NULL)
    d<-fpq_roi_independent_identities(independent(),catalog,r$manifest$job$extraction$ion_mode,input$independent_id,input$independent_identity_format %||% "canonical",input$independent_mode %||% "")
    out<-fpq_roi_correspondence_view(fpq_roi_correspondence(selected_effects(),d,input$independent_id,input$independent_mz,input$independent_effect,isTRUE(input$independent_direction)))
    if(!is.null(highlight())){h<-highlight();j<-match(out$feature_id,h$feature_id);for(k in setdiff(names(h),"feature_id"))out[[paste0("metadata: ",k)]]<-h[[k]][j]};out})
  independent_settings<-function()list(source=independent_source(),worksheet=input$independent_sheet,
      feature_id_column=input$independent_id,target_mz_column=input$independent_mz,effect_column=input$independent_effect,
      identity_format=input$independent_identity_format %||% "canonical",ion_mode_column=input$independent_mode %||% "",
      same_mode_and_direction_confirmed=isTRUE(input$independent_direction),region_definition=input$result_variant,
      normalization=input$result_normalization,comparison_id=input$result_comparison,descriptive_threshold=log2(1.2),highlight_column=input$highlight_column,highlight_source=if(is.null(input$highlight_metadata))NULL else list(name=input$highlight_metadata$name,sha256=tolower(fpq_hash_file(input$highlight_metadata$datapath))))
  output$correspondence_table<-DT::renderDT({d<-correspondence();DT::datatable(fpq_roi_readable_table(d),rownames=FALSE,filter="top",options=list(pageLength=10,scrollX=TRUE))})
  output$correspondence_summary<-shiny::renderTable({d<-correspondence();fpq_roi_correspondence_summary(d)})
  output$correspondence_plot<-shiny::renderPlot({shiny::req(run(),independent(),input$independent_direction);draw("correspondence")},res=110)
  output$result_csv<-shiny::downloadHandler(filename=function()"Regional_Results.zip",content=function(file){r<-run();shiny::req(r);zip::zipr(file,list.files(file.path(r$path,"Results"),full.names=TRUE),root=file.path(r$path,"Results"))})
  output$correspondence_csv<-shiny::downloadHandler(filename=function()"Spatial_Quantitative_Correspondence.csv",content=function(file)fpq_roi_write_csv_utf8(correspondence(),file,row.names=FALSE,na=""))
  output$result_plot<-shiny::downloadHandler(filename=function()paste0("Regional_",input$plot_export_kind,".",input$plot_export_format),content=function(file){fmt<-input$plot_export_format;if(fmt=="png")grDevices::png(file,width=7,height=5,units="in",res=600)else if(fmt=="pdf")grDevices::pdf(file,width=7,height=5)else grDevices::svg(file,width=7,height=5);on.exit(grDevices::dev.off());draw(input$plot_export_kind)})
  output$result_workbook<-shiny::downloadHandler(filename=function()"Spatial_ROI_Reproducibility.xlsx",content=function(file){r<-run();shiny::req(r);wb<-openxlsx::createWorkbook();openxlsx::modifyBaseFont(wb,fontName="Arial",fontSize=10);sheets<-list(Regional_intensities=r$intensities,Fold_changes=r$effects,Feature_metadata=r$features,
      Run_manifest=data.frame(JSON=substring(jsonlite::toJSON(r$manifest,auto_unbox=TRUE,pretty=TRUE,digits=NA),seq(1,nchar(jsonlite::toJSON(r$manifest,auto_unbox=TRUE,pretty=TRUE,digits=NA)),30000),seq(30000,nchar(jsonlite::toJSON(r$manifest,auto_unbox=TRUE,pretty=TRUE,digits=NA))+29999,30000))))
    if(!is.null(independent())&&isTRUE(input$independent_direction)){sheets$Correspondence<-correspondence();sheets$Independent_values<-independent();sheets$Independent_source<-data.frame(JSON=as.character(jsonlite::toJSON(independent_settings(),auto_unbox=TRUE,pretty=TRUE,digits=NA)));if(!is.null(highlight()))sheets$Highlight_metadata<-highlight()}
    for(i in seq_along(r$manifest$job$regional$assignments)){v<-r$manifest$job$regional$assignments[[i]];sheets[[paste0("Regions_",i)]]<-fpq_roi_read_csv_utf8(v$csv$path,check.names=FALSE);sheets[[paste0("Region_config_",i)]]<-data.frame(JSON=readLines(v$sidecar$path,warn=FALSE))}
    for(n in names(sheets)){d<-sheets[[n]];for(k in names(d))if(is.numeric(d[[k]])&&any(is.infinite(d[[k]]))){v<-d[[k]];d[[k]]<-ifelse(is.na(v),NA_character_,ifelse(is.infinite(v),ifelse(v>0,"Inf","-Inf"),sprintf("%.17g",v)))};openxlsx::addWorksheet(wb,n);openxlsx::writeData(wb,n,d);openxlsx::freezePane(wb,n,firstRow=TRUE);if(ncol(d)>1)openxlsx::addFilter(wb,n,rows=1,cols=seq_len(ncol(d)));openxlsx::addStyle(wb,n,openxlsx::createStyle(textDecoration="bold",fgFill="#E8EEF4",fontName="Arial",fontSize=10),rows=1,cols=seq_len(ncol(d)),gridExpand=TRUE);openxlsx::setColWidths(wb,n,cols=seq_len(ncol(d)),widths=20)}
    for(i in seq_along(sheets))fpq_roi_workbook_dimension(wb,i,sheets[[i]])
    openxlsx::saveWorkbook(wb,file,overwrite=TRUE)
  })
  output$run_bundle<-shiny::downloadHandler(filename=function()"Spatial_ROI_Reproducibility.zip",content=function(file){r<-run();shiny::req(r);dir<-tempfile("bundle-",tmpdir=work);dir.create(dir);files<-c(file.path(r$path,c("Run_Manifest.json","Extraction_Job.json","Regional_Job.json","Progress.json")),list.files(file.path(r$path,"Results"),full.names=TRUE));file.copy(files,dir)
    file.copy(r$manifest$job$extraction$registered_catalog$path,file.path(dir,"Registered_MZmine_Features.csv"))
    if(!is.null(independent())&&isTRUE(input$independent_direction)){
      fpq_roi_write_csv_utf8(correspondence(),file.path(dir,"Spatial_Quantitative_Correspondence.csv"),row.names=FALSE,na="")
      file.copy(input$independent_file$datapath,file.path(dir,paste0("Independent_Source.",tools::file_ext(input$independent_file$name))))
      fpq_atomic_write_json(independent_settings(),file.path(dir,"Independent_Column_Mapping.json"));if(!is.null(highlight()))fpq_roi_write_csv_utf8(highlight(),file.path(dir,"Highlight_Metadata.csv"),row.names=FALSE,na="")
    }
    for(i in seq_along(r$manifest$job$regional$assignments)){v<-r$manifest$job$regional$assignments[[i]];file.copy(v$csv$path,file.path(dir,paste0("Regions_",i,".csv")));file.copy(v$sidecar$path,file.path(dir,paste0("Regions_",i,".csv.roi.json")))}
    writeLines("Original experimental spectra and complete pixel arrays remain at the checksummed paths in Run_Manifest.json. This portable review bundle excludes those large binary files. No biological inference from pixels is performed.",file.path(dir,"CONTENTS.txt"));zip::zipr(file,list.files(dir),root=dir)
  })

  reference_service<-fpq_roi_reference_server(input,output,session,files,feature_plan,run,getcfg,notify_error)
  default_directory<-function(){p<-project();if(is.null(p))file.path(path.expand("~"),"FullPixel_Spatial_ROI_Runs")else file.path(p$root,"Spatial_ROI_Runs")}
  output$default_run_directory<-shiny::renderText(paste("Effective computational output parent:",if(nzchar(trimws(input$run_directory %||% "")))input$run_directory else default_directory(),"Each run receives a unique subfolder."))
  for(id in c("run_directory","export_directory","restore_directory"))local({key<-id;picker<-paste0("pick_",key);shinyFiles::shinyDirChoose(input,picker,roots=shinyFiles::getVolumes(),session=session);shiny::observeEvent(input[[picker]],{p<-shinyFiles::parseDirPath(shinyFiles::getVolumes(),input[[picker]]);if(length(p)&&nzchar(p))shiny::updateTextInput(session,key,value=p)})})
  shiny::observeEvent(run(),{r<-run();if(is.null(r))return();mode<-gsub("[^A-Za-z0-9_-]","_",r$manifest$job$extraction$ion_mode);shiny::updateTextInput(session,"export_filename",value=paste0("Spatial_ROI_Results_",mode,".xlsx"));shiny::updateTextInput(session,"export_directory",value=file.path(dirname(r$path),"Excel_Exports"))})
  output$completion_summary<-shiny::renderUI({r<-run();if(is.null(r))return(htmltools::tags$div(class="roi-completion-card",htmltools::tags$h3("No completed quantification"),htmltools::tags$p("Execute regional quantification or resume a completed run from Import data.")));v<-r$definition_info[[1]];comparisons<-unique(r$effects[,c("numerator_name","reference_name")]);htmltools::tags$section(class="roi-completion-card",
   htmltools::tags$div(class="roi-completion-heading",shiny::icon("check-circle"),htmltools::tags$div(htmltools::tags$h3("Quantification complete"),htmltools::tags$p(if(run_origin()=="restored")"Completed analysis restored. Your results are ready to export."else"Your results are ready to export."))),
   htmltools::tags$div(class="roi-result-kpis",htmltools::tags$div("Molecular features",htmltools::tags$strong(nrow(r$features))),htmltools::tags$div("Assigned pixels",htmltools::tags$strong(format(sum(unlist(v$counts)),big.mark=","))),htmltools::tags$div("Specimen regions",htmltools::tags$strong(length(v$counts)))),
   htmltools::tags$div(class="roi-result-line",htmltools::tags$span("Comparison"),htmltools::tags$strong(paste(paste(comparisons$numerator_name,"versus",comparisons$reference_name),collapse=", "))),
   htmltools::tags$div(class="roi-result-line",htmltools::tags$span("Normalization"),htmltools::tags$strong(if((r$manifest$job$ui_settings$normalization %||% "TIC")=="TIC")"Full-spectrum TIC"else"RAW")),
   if(run_origin()=="restored")htmltools::tags$p(class="roi-help",paste("Restored primary region definition:",v$label)),if(length(r$definition_info)>1L)htmltools::tags$p(class="roi-help",paste(length(r$definition_info),"separate region definitions retained in the workbook. Counts above describe the primary run definition.")))})
  output$export_sheet_count<-shiny::renderText(paste("Excel (.xlsx) \u00b7",if(is.null(files$get("independent_file")))4 else 5,"worksheets"))
  exported<-shiny::reactiveVal(NULL);export_failure<-shiny::reactiveVal(NULL);sum_cache<-shiny::reactiveVal(NULL)
  shiny::observeEvent(input$export_excel,{
   export_failure(NULL);exported(NULL)
   tryCatch({r<-run();if(is.null(r))stop("Complete quantification before exporting")
    name<-trimws(input$export_filename);if(!grepl("[.]xlsx$",name,ignore.case=TRUE)||grepl('[<>:"/\\\\|?*]',name)||name%in%c(".xlsx","..xlsx"))stop("Use a valid Excel filename ending in .xlsx, without directory separators")
    dir<-trimws(input$export_directory);if(!grepl("^[A-Za-z]:[/\\\\]|^/|^\\\\\\\\",dir))stop("Choose an absolute export directory")
    dir.create(dir,recursive=TRUE,showWarnings=FALSE);if(!dir.exists(dir))stop("Export directory is unavailable")
    dest<-file.path(dir,name);if(file.exists(dest))stop("This workbook already exists. Choose a new filename; existing files are preserved.")
    fpq_roi_read_results(r$path) # Recheck immutable run checksums before export.
    reference<-reference_service$for_run(r)
    shiny::withProgress(message="Exporting complete scientific workbook",value=.1,{
      cached<-sum_cache();if(is.null(cached)||!identical(cached$path,r$path)){r<-fpq_roi_complete_sums(r,work,input$python,repository_root);sum_cache(r)}else r<-cached
      shiny::incProgress(.45,detail="Writing live formulas and original pixel assignments")
      result<-fpq_roi_export_workbook(r,dest,reference,input$python,repository_root)
      shiny::incProgress(.45,detail="Formula caches and replay artifacts saved")
      exported(result)
    })
   },error=function(e){export_failure(conditionMessage(e));notify_error(e)})
   session$sendCustomMessage("fpq-roi-export-finished",list(id=session$ns("export_excel")))
  })
  output$export_location<-shiny::renderUI({if(!is.null(export_failure()))return(htmltools::tags$p(class="roi-conflict error",export_failure()));x<-exported();if(is.null(x))return(NULL);htmltools::tags$div(class="roi-information",htmltools::tags$strong("Excel workbook saved"),htmltools::tags$p(x$path,style="overflow-wrap:anywhere"),shiny::actionButton(session$ns("open_export"),"Open workbook"),shiny::actionButton(session$ns("locate_export"),"Open containing folder"))})
  shiny::observeEvent(input$open_export,{shiny::req(exported());shell.exec(exported()$path)})
  shiny::observeEvent(input$locate_export,{shiny::req(exported());shell.exec(dirname(exported()$path))})
  shiny::observeEvent(input$back_quantification,shiny::updateRadioButtons(session,"stage",selected="quant"))
  shiny::observeEvent(input$new_analysis,{if(live())notify_error(simpleError("Wait for the running quantification or cancel it before starting a new analysis"))else session$reload()})

  list(state=runstate,result=run,stale=stale)
 })
}
