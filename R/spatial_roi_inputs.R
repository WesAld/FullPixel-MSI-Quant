# Local paths and browser uploads converge on the same validated file record.
fpq_roi_local_file_ui <- function(ns,id,label,accept) {
 htmltools::tags$div(class="roi-local-file",shiny::fileInput(ns(id),label,accept=accept),
  htmltools::tags$div(class="roi-path-row",shiny::textInput(ns(paste0(id,"_path")),"Or paste an absolute file path",placeholder="C:\\folder\\file"),shiny::actionButton(ns(paste0(id,"_use_path")),"Use path")))
}
fpq_roi_local_files <- function(input,output,session,ids,on_error) {
 files<-setNames(lapply(ids,function(id)shiny::reactiveVal(NULL)),ids)
 set<-function(id,value)files[[id]](value)
 for(id in ids)local({key<-id
  shiny::observeEvent(input[[key]],{set(key,input[[key]]);shiny::updateTextInput(session,paste0(key,"_path"),value="")})
  shiny::observeEvent(input[[paste0(key,"_use_path")]],{
   tryCatch({p<-trimws(input[[paste0(key,"_path")]]);if(!nzchar(p)||!file.exists(p)||dir.exists(p))stop("File does not exist: ",p)
    set(key,list(name=basename(p),datapath=normalizePath(p,winslash="/",mustWork=TRUE),size=file.info(p)$size,type="local-path"))
   },error=function(e){set(key,NULL);on_error(e)})
  })
 })
 list(get=function(id)files[[id]](),clear=function(id){set(id,NULL);shiny::updateTextInput(session,paste0(id,"_path"),value="")})
}
fpq_roi_ssc_parameters <- function(x) {
 if(!inherits(x,"SpatialShrunkenCentroids"))return(list(method="External SSC assignments",parameters="Not recorded"))
 m<-methods::slot(x,"model");out<-list(method="Cardinal spatial shrunken centroids")
 for(k in intersect(c("k","r","s","weights"),names(m)))if(is.atomic(m[[k]])&&length(m[[k]])==1L)out[[k]]<-m[[k]]
 out
}
fpq_roi_independent_ui <- function(ns) {
 t<-htmltools::tags
 t$details(t$summary("Independent quantitative results (optional)"),t$p("Import a native FullPixel-MSI-Quant workbook or a compatible external table. Regional quantification also works without a reference."),
  fpq_roi_local_file_ui(ns,"independent_file","Quantitative reference workbook or CSV",c(".xlsx",".csv")),shiny::actionButton(ns("clear_independent"),"Remove reference"),shiny::uiOutput(ns("independent_import_status")),
  t$details(t$summary("Advanced external-table mapping"),shiny::selectInput(ns("independent_sheet"),"Worksheet",choices=character()),
   shiny::selectInput(ns("independent_identity_format"),"Feature identity format",c("Canonical mode|target ID"="canonical","Registered MZmine target ID"="target","Original MZmine feature ID"="original")),
   shiny::selectInput(ns("independent_mode"),"Ion-mode column (if present)",choices=c("Use registered ion mode"="")),
   shiny::selectInput(ns("independent_id"),"Feature ID column",choices=character()),shiny::selectInput(ns("independent_mz"),"Target m/z column",choices=character()),shiny::selectInput(ns("independent_effect"),"Full-data log\u2082FC column",choices=character()),
   shiny::selectInput(ns("independent_normalization"),"Reference normalization",c("TIC","RAW","RMS","MEDIAN")),shiny::textInput(ns("independent_numerator"),"Reference numerator label"),shiny::textInput(ns("independent_reference"),"Reference denominator label")))
}
