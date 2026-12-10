fpq_roi_quantification_ui <- function(ns) {
 t<-htmltools::tags
 t$div(class="roi-stage-layout",
  t$aside(class="roi-control-panel",t$h3("Approved regions"),shiny::uiOutput(ns("quant_region_summary")),t$hr(),t$h3("Molecular features"),
   shiny::selectInput(ns("feature_ion_mode"),"Registered ion mode",choices=character()),
   shiny::radioButtons(ns("feature_selection"),NULL,choices=fpq_roi_feature_options(),selected="annotated"),shiny::uiOutput(ns("feature_counts")),
   shiny::downloadButton(ns("selected_features"),"Selected feature metadata",class="roi-wide"),
   t$p(class="roi-help","Extract previously registered MZmine targets. No new feature detection; molecular names are optional."),
   shiny::actionButton(ns("return_assign"),"Edit assignments",class="roi-wide")),
  t$section(class="roi-stage-content",t$h3("Regional quantification"),shiny::uiOutput(ns("quantification_status")),
   t$div(class="roi-quant-grid",t$div(t$h4("Experimental comparison"),
      shiny::selectInput(ns("numerator"),"Numerator specimen",choices=character()),shiny::selectInput(ns("reference"),"Reference specimen",choices=character()),
      shiny::actionButton(ns("add_comparison"),"Add comparison"),shiny::uiOutput(ns("comparison_list"))),
    t$div(t$h4("Extraction and normalization"),shiny::selectInput(ns("quant_normalization"),"Primary result view",c("Full-spectrum TIC"="TIC","Raw target intensity"="RAW"),selected="TIC"),
      t$p(class="roi-help","\u00b110 ppm summed-centroid extraction is fixed to the validated methodology. RAW and TIC are both saved; selecting a primary view does not repeat normalization."),
      htmltools::tags$div(class="roi-path-row",shiny::textInput(ns("run_directory"),"Run output parent folder (optional)"),shinyFiles::shinyDirButton(ns("pick_run_directory"),"Browse folder","Select computational output folder")),shiny::textOutput(ns("default_run_directory")))),
   t$details(t$summary("Separate region definitions / sensitivity analysis"),
    fpq_roi_local_file_ui(ns,"variant_assignment","Saved region workbook or CSV",c(".xlsx",".csv")),fpq_roi_local_file_ui(ns,"variant_sidecar","Matching .roi.json (CSV only)",".json"),
    shiny::uiOutput(ns("variant_add_action")),shiny::uiOutput(ns("variant_list")),
    shiny::checkboxInput(ns("include_variants"),"Also quantify retained definitions",TRUE),
    shiny::checkboxInput(ns("allow_sensitivity"),"Authorize explicitly labelled unapproved sensitivity definitions",FALSE),
    shiny::actionButton(ns("clear_variants"),"Clear retained definitions"),t$p(class="roi-help","The active approved assignment is never replaced by a sensitivity definition. No automatic manuscript promotion.")),
   t$details(t$summary("Independent quantitative comparison (optional)"),shiny::selectInput(ns("reference_comparison"),"Spatial comparison for correspondence",choices=character()),shiny::textOutput(ns("reference_direction_text")),shiny::checkboxInput(ns("independent_direction"),"I confirm the independent and spatial numerator/reference identities and normalization agree",FALSE)),
   t$details(t$summary("Selected feature preview"),shiny::tableOutput(ns("feature_preview"))),
   shiny::uiOutput(ns("execution_status")),
   t$div(class="roi-execution-actions",shiny::uiOutput(ns("run_quantification_action")),shiny::actionButton(ns("cancel_quantification"),"Cancel running job")),
   t$p(class="roi-help","All acquired coordinates are retained. Results describe this acquisition; individual pixels are not independent biological replicates.")))
}

fpq_roi_results_inspection_ui <- function(ns) {
 t<-htmltools::tags
 t$div(class="roi-stage-layout",
  t$aside(class="roi-control-panel",t$h3("Results view"),
   shiny::selectInput(ns("result_variant"),"Region definition",choices=character()),
   shiny::selectInput(ns("result_comparison"),"Experimental comparison",choices=character()),
   shiny::selectInput(ns("result_normalization"),"Intensity strategy",c("TIC","RAW")),
   shiny::selectizeInput(ns("result_feature"),"Molecular feature",choices=character()),
   shiny::downloadButton(ns("result_csv"),"Complete result tables",class="roi-wide"),
   shiny::downloadButton(ns("result_workbook"),"Reproducibility workbook",class="roi-wide"),
   shiny::downloadButton(ns("run_bundle"),"Reproducibility ZIP",class="roi-wide"),
   t$details(t$summary("Export displayed figure"),
    shiny::selectInput(ns("plot_export_kind"),"Plot",c("Regional means"="intensity","Detection frequency"="detection","Correspondence"="correspondence")),
    shiny::selectInput(ns("plot_export_format"),"Format",c("600 dpi PNG"="png","Vector PDF"="pdf","Vector SVG"="svg")),shiny::downloadButton(ns("result_plot"),"Export figure")),
   t$details(t$summary("Assignment outputs"),shiny::downloadButton(ns("export"),"Assignment workbook"),shiny::downloadButton(ns("export_csv"),"Assignment CSV ZIP"),shiny::downloadButton(ns("ssc_export"),"SSC workbook"),shiny::actionButton(ns("save_project"),"Save assignment checkpoint"),shiny::actionButton(ns("load_project"),"Restore checkpoint")),
   shiny::actionButton(ns("results_edit"),"Return to regions",class="roi-wide")),
  t$section(class="roi-stage-content",t$h3("Regional molecular results"),shiny::uiOutput(ns("run_summary")),
   t$details(t$summary("Restore completed run"),shiny::textInput(ns("restore_directory"),"Completed regional run directory"),shiny::actionButton(ns("restore_run"),"Verify and restore run")),
   shiny::tabsetPanel(id=ns("result_tabs"),
    shiny::tabPanel("Feature overview",t$div(class="roi-result-plots",shiny::plotOutput(ns("intensity_plot")),shiny::plotOutput(ns("detection_plot"))),shiny::tableOutput(ns("feature_effect"))),
    shiny::tabPanel("Regional intensities",DT::DTOutput(ns("regional_table"))),
    shiny::tabPanel("Fold changes",DT::DTOutput(ns("effect_table"))),
    shiny::tabPanel("Correspondence",t$p(class="roi-help","Import an independent, single-comparison feature-level table. Match by exact stable feature ID and measured target mass, never by molecular name or nearest m/z. Spatial and quantitative campaigns remain independent."),
     shiny::fileInput(ns("independent_file"),"Independent quantitative CSV or XLSX",accept=c(".csv",".xlsx")),shiny::selectInput(ns("independent_sheet"),"Worksheet",choices=character()),
     shiny::selectInput(ns("independent_identity_format"),"Feature identity format",c("Canonical mode|target ID"="canonical","Registered MZmine target ID"="target","Original MZmine feature ID"="original")),
     shiny::selectInput(ns("independent_mode"),"Ion-mode column (if present)",choices=c("Use completed run's ion mode"="")),
     t$div(class="roi-quant-grid",shiny::selectInput(ns("independent_id"),"Feature ID column",choices=character()),shiny::selectInput(ns("independent_mz"),"Target m/z column",choices=character()),shiny::selectInput(ns("independent_effect"),"log2FC column",choices=character())),
     shiny::checkboxInput(ns("independent_direction"),"I confirm the independent effects use the same ion mode and numerator/reference direction",FALSE),
     t$p(class="roi-help","Weak effects: either absolute log\u2082 fold change below log\u2082(1.2) = 0.263034; descriptive classification, not significance. No features are excluded."),shiny::fileInput(ns("highlight_metadata"),"Optional spatial-specificity / jackknife metadata (CSV; exact feature_id)",accept=".csv"),shiny::selectInput(ns("highlight_column"),"Optional metadata highlight",choices=c("Direction / weak-effect classes"="")),shiny::uiOutput(ns("result_definition")),shiny::tableOutput(ns("correspondence_summary")),shiny::plotOutput(ns("correspondence_plot"),height="650px"),shiny::downloadButton(ns("correspondence_csv"),"Export correspondence"),DT::DTOutput(ns("correspondence_table"))),
    shiny::tabPanel("Assignment integrity",shiny::uiOutput(ns("results_approval")),shiny::tableOutput(ns("counts")),t$details(t$summary("Current configuration"),shiny::verbatimTextOutput(ns("results_configuration")))))))
}

# The ordinary Results page is an export destination. Legacy inspection services remain available internally.
fpq_roi_results_ui <- function(ns) {
 t<-htmltools::tags
 t$div(class="roi-results-simple",shiny::uiOutput(ns("completion_summary")),
  t$section(class="roi-export-card",t$h3("Export results"),
   t$div(class="roi-export-kind",shiny::icon("file-excel"),t$div(t$strong("Complete results workbook"),shiny::textOutput(ns("export_sheet_count")))),
   shiny::textInput(ns("export_filename"),"File name","Spatial_ROI_Results.xlsx"),
   t$div(class="roi-path-row",shiny::textInput(ns("export_directory"),"Export folder"),shinyFiles::shinyDirButton(ns("pick_export_directory"),"Browse","Select final Excel export folder")),
   t$p(class="roi-help","Paste a directory path or browse to select a folder. The completed computational run is kept separately."),
   shiny::actionButton(ns("export_excel"),"Export Excel workbook",icon=shiny::icon("file-export"),class="btn-primary roi-wide"),shiny::uiOutput(ns("export_location"))),
  t$div(class="roi-results-navigation",shiny::actionButton(ns("back_quantification"),"Back to quantification"),shiny::actionButton(ns("new_analysis"),"Start new analysis")))
}
