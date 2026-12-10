# Approved four-stage presentation. Scientific assignment policy remains separate.
fpq_roi_ui_color<-function(s) {
 if(grepl("^cluster:[0-9]+$",s)) {
   k<-as.integer(sub("^cluster:","",s));p<-c("#929EAD","#D5AD43","#7966B8","#348EB9","#409C80","#B9658C","#77833D","#93744D")
   return(p[((k-1L)%%length(p))+1L])
 }
 h<-0;for(v in utf8ToInt(s))h<-(h*31+v)%%2^32
 sprintf("hsl(%.4f,58%%,48%%)",(h*137.507764)%%360)
}
fpq_roi_region_colors<-function(names) setNames(c(c("#3E82B9","#179C85","#A565B7","#D48742","#708C45","#B66077"),grDevices::hcl.colors(18,"Dynamic"))[seq_along(names)],names)
fpq_spatial_roi_ui <- function(id) {
 options(shiny.maxRequestSize=max(getOption("shiny.maxRequestSize",5*1024^2),512*1024^2))
 ns<-shiny::NS(id);tag<-htmltools::tags
 toolbar<-function(action,label,icon)tag$button(type="button",class="roi-view-button",`data-roi-action`=action,title=label,`aria-label`=label,shiny::icon(icon))
 htmltools::tagList(
  tag$link(rel="stylesheet",href="spatial_roi_assets/spatial_roi.css"),tag$script(src="spatial_roi_assets/spatial_roi_viewer.js"),
  tag$div(id=ns("layout"),class="fpq-roi-app",
   tag$header(class="roi-heading",tag$h2("Spatial ROI Quantification"),tag$span("Spatial workflow \u00b7 v2.1.0",class="roi-checkpoint")),
   shiny::radioButtons(ns("stage"),NULL,choices=c("Import data"="import","Assign regions"="assign","Quantification"="quant","Results"="results"),selected="import",inline=TRUE),
   shiny::uiOutput(ns("progress")),shiny::conditionalPanel("input.stage !== 'results'",ns=ns,shiny::uiOutput(ns("project_status")),shiny::uiOutput(ns("integrity_status")),tag$div(class="roi-live-status",`aria-live`="polite",shiny::textOutput(ns("status")))),
   shiny::conditionalPanel("input.stage === 'import'",ns=ns,
    tag$div(class="roi-stage-layout",
     tag$aside(class="roi-control-panel",tag$h3("Acquisition"),shiny::textInput(ns("acquisition_name"),"Acquisition identifier","Acquisition_1"),tag$p(class="roi-help","Read the original files or import their registered spectrum map. No target intensities are extracted."),
      tag$details(tag$summary("Original imzML / IBD"),shiny::textInput(ns("imzml_path"),"imzML file"),shinyFiles::shinyFilesButton(ns("pick_imzml"),"Browse imzML","Select imzML",multiple=FALSE),shiny::textInput(ns("ibd_path"),"IBD file"),shinyFiles::shinyFilesButton(ns("pick_ibd"),"Browse IBD","Select IBD",multiple=FALSE),tag$details(tag$summary("Advanced settings"),shiny::textInput(ns("python"),"Python executable","python")),shiny::actionButton(ns("read_acquisition"),"Register acquisition",class="btn-primary")),
      tag$details(tag$summary("Advanced: registered spectrum map"),shiny::fileInput(ns("map"),"Registered spectrum map",accept=c(".csv",".xlsx"))),tag$hr(),tag$h3("SSC segmentation model"),fpq_roi_local_file_ui(ns,"ssc","SSC segmentation model",c(".csv",".xlsx",".rds",".RData")),shiny::uiOutput(ns("ssc_model_selector")),shiny::uiOutput(ns("ssc_model_info")),shiny::uiOutput(ns("import_action"))),
     tag$section(class="roi-stage-content",tag$h3("Reproducible spatial inputs"),shiny::uiOutput(ns("registration_status")),shiny::uiOutput(ns("registered_feature_source")),tag$div(class="roi-information",tag$h4("Original spectrum identity"),tag$p("Acquisition, spectrum index and ID, and original x/y/z coordinates are matched one-to-one. Incomplete, duplicated or filtered SSC maps are rejected.")),tag$div(class="roi-information",tag$h4("Chemical domains, not confirmed anatomy"),tag$p("All acquired coordinates and the central region remain in the dataset. Treatment identity is assigned by the researcher, not inferred from molecular signals.")),
      tag$details(tag$summary("Restore a previously saved region assignment"),tag$p("Use this option to reproduce previously saved specimen regions without manually selecting clusters and placing anchors again."),tag$p("A compatible workbook includes its configuration. An assignment CSV requires its matching JSON sidecar."),fpq_roi_local_file_ui(ns,"replay","Assignment workbook or CSV",c(".xlsx",".csv")),fpq_roi_local_file_ui(ns,"replay_meta","CSV .roi.json sidecar (CSV only)",".json"),shiny::checkboxInput(ns("config_replay"),"Verify configuration replay pixel-by-pixel",TRUE),shiny::uiOutput(ns("restore_action"))),
      fpq_roi_independent_ui(ns),tag$details(tag$summary("Resume a completed analysis (optional)"),shiny::textInput(ns("restore_directory"),"Completed regional run directory"),shinyFiles::shinyDirButton(ns("pick_restore_directory"),"Browse folder","Select completed run"),shiny::actionButton(ns("restore_run"),"Verify and restore completed run"))))),
   shiny::conditionalPanel("input.stage === 'assign'",ns=ns,
    tag$div(class="roi-stage-layout roi-assignment-layout",
     tag$aside(class="roi-control-panel",tag$h3("Acquisition"),shiny::selectInput(ns("acquisition"),NULL,choices=character()),shiny::uiOutput(ns("acquisition_info")),shiny::selectInput(ns("plane"),"z plane",choices=character()),tag$hr(),tag$h3("SSC clusters"),shiny::checkboxGroupInput(ns("clusters"),NULL,choices=character(),inline=FALSE),tag$hr(),tag$h3("Specimen regions"),shiny::uiOutput(ns("specimen_cards")),shiny::actionButton(ns("add_specimen"),"+ Add specimen",class="roi-wide"),
      tag$details(class="roi-advanced",tag$summary("Advanced settings"),
       shiny::selectInput(ns("specimen"),"Active specimen",choices=character()) ,shiny::selectInput(ns("tool"),"Map click action",c("Place specimen anchor"="anchor","Place separator"="separator")),
       shiny::numericInput(ns("pitch"),"Fallback pixel pitch (\u00b5m); registered acquisition takes precedence",0,min=0),shiny::numericInput(ns("anchor_um"),"New anchor side (\u00b5m)",200,min=1),shiny::numericInput(ns("anchor_pixels"),"New anchor side when pitch unknown (pixels)",17,min=1),shiny::numericInput(ns("minimum"),"Minimum overlap (pixels)",10,min=1),
       shiny::numericInput(ns("anchor_x"),"Anchor x",1),shiny::numericInput(ns("anchor_y"),"Anchor y",1),shiny::numericInput(ns("anchor_z"),"Anchor z",1),shiny::actionButton(ns("numerical_anchor"),"Add numerical anchor"),
       shiny::selectInput(ns("axis"),"Separator axis",c("x","y")),shiny::numericInput(ns("boundary_value"),"Separator coordinate",1),shiny::numericInput(ns("band"),"Exclusion half-width (pixels)",0,min=0),shiny::actionButton(ns("numerical_separator"),"Add separator"),shiny::actionButton(ns("clear_anchors"),"Clear anchors"),shiny::actionButton(ns("clear_boundaries"),"Clear separators"),tag$p(class="roi-help","Four-neighbour connectivity. Initial anchor size and overlap are configurable usability defaults, not universally validated scientific parameters."),tag$details(tag$summary("Recorded configuration"),shiny::verbatimTextOutput(ns("configuration"))))),
     tag$section(class="roi-stage-content",
      tag$div(class="roi-workspace",shiny::uiOutput(ns("anchor_instruction")),tag$div(class="roi-workspace-heading",tag$span("Segmentation workspace"),tag$div(class="roi-view-tools",toolbar("zoom-in","Zoom in","search-plus"),toolbar("zoom-out","Zoom out","search-minus"),toolbar("pan","Toggle pan mode","arrows-alt"),toolbar("fit","Fit acquisition","compress"),toolbar("expand","Expand / restore workspace","expand"),toolbar("snapshot","Save viewer PNG","camera"))),
       tag$div(title="Anchors identify connected specimen-associated regions. They do not define the final quantification boundaries.",shiny::checkboxInput(ns("show_anchors_both"),"Show anchors in both maps",FALSE)),tag$div(id=ns("viewer"),class="fpq-roi-viewer",tag$div(class="fpq-roi-grid roi-viewer-grid",tag$div(class="roi-canvas-panel",tag$h4("Original SSC"),tag$canvas(class="roi-original",width=900,height=650,role="img",`aria-label`="SSC raster: inspect, click an anchor, zoom or pan")),tag$div(class="roi-canvas-panel",tag$h4("Assigned regions"),tag$canvas(class="roi-assigned",width=900,height=650,role="img",`aria-label`="Synchronized experimental region assignment raster"))),tag$p(class="fpq-roi-hover","Hover to inspect an acquired pixel; click to place the active specimen's anchor."),tag$div(class="roi-legend"))),
      shiny::uiOutput(ns("assignment_summary")),shiny::uiOutput(ns("conflict_indicator")),shiny::uiOutput(ns("approve_action")),tag$p(class="roi-help","Chemical-domain boundaries guide the region shape. No smoothing, hole filling, intensity optimization or deletion of acquired pixels.")))),
   shiny::conditionalPanel("input.stage === 'quant'",ns=ns,fpq_roi_quantification_ui(ns)),
   shiny::conditionalPanel("input.stage === 'results'",ns=ns,fpq_roi_results_ui(ns))))
}
