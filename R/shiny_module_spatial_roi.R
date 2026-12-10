fpq_spatial_roi_server <- function(id,state=NULL,repository_root=fpq_repo_root()) {

 shiny::moduleServer(id,function(input,output,session){

  map <- shiny::reactiveVal(NULL); pixels <- shiny::reactiveVal(NULL); result <- shiny::reactiveVal(NULL)

  cfg <- shiny::reactiveVal(list(acquisitions=list())); approved <- shiny::reactiveVal(FALSE); message <- shiny::reactiveVal("Import an acquisition spectrum map and complete SSC assignments.")

  integrity<-shiny::reactiveVal(list(status="empty",message="No assignment verified")); replay_source<-shiny::reactiveVal(NULL)
  integrity_ok<-function()!integrity()$status%in%c("pending","failed")
  require_integrity<-function(){if(!integrity_ok())stop("Assignment integrity unresolved: ",integrity()$message)}
  geometry<-shiny::reactiveVal(list());invalidated<-shiny::reactiveVal(FALSE);problem<-shiny::reactiveVal(FALSE)
  view_settings<-function()list(show_anchors_both=isTRUE(input$show_anchors_both),export="assigned_map_png",normalization="none_display_only")
  metadata_config<-function(c){all<-cfg();all$acquisitions[[current()]]<-c;cfg(fpq_roi_registry(all))}
  project<-function()if(is.null(state))NULL else state$project()


  provenance <- shiny::reactiveVal(list()); work <- tempfile("fpq-roi-");dir.create(work)

  plane_choices_key <- ""
  current <- function() input$acquisition %||% ""
  current_pitch<-function(a=current())fpq_roi_effective_pitch(geometry(),a,input$pitch %||% 0)

  defaults <- function()list(connectivity=4L,selected_clusters=character(),anchors=list(),boundaries=list(),domains=list(),qc_regions=list(),specimen_names=character(),minimum_overlap=10L,coordinate_origin="original",spectrum_index_origin=0L)

  getcfg <- function(a=current())cfg()$acquisitions[[a]] %||% defaults()

  updatecfg <- function(c,a=current()){require_integrity();integrity(list(status="validated",message="Current specimen regions changed; approval is required"));all<-cfg();all$acquisitions[[a]]<-c;cfg(fpq_roi_registry(all));invalidated(isTRUE(approved())||invalidated());approved(FALSE);result(NULL);tryCatch(recompute(),error=function(e){clear_view();stop(e)})}

  clear_view<-function(){session$sendCustomMessage("fpq-roi-clear",list(id=session$ns("viewer")))}

  safe <- function(expr)tryCatch({problem(FALSE);force(expr)},error=function(e){if(exists("registration",inherits=TRUE)&&identical(registration()$status,"running")&&is.null(registration_proc()))registration(list(status="failed",message=conditionMessage(e)));problem(TRUE);if(grepl("checksum|Configuration replay|integrity",conditionMessage(e),ignore.case=TRUE)){integrity(list(status="failed",message=conditionMessage(e)));approved(FALSE);result(NULL);clear_view();shiny::showNotification(conditionMessage(e),id="roi-assignment-integrity",type="error",duration=NULL)}else shiny::showNotification(conditionMessage(e),type="error",duration=10);message(conditionMessage(e))})
  files<-fpq_roi_local_files(input,output,session,c("ssc","replay","replay_meta","independent_file","variant_assignment","variant_sidecar"),function(e){problem(TRUE);message(conditionMessage(e));shiny::showNotification(conditionMessage(e),type="error")})
  file_input<-files$get
  registration<-shiny::reactiveVal(list(status="empty",message="Register an original acquisition to begin"));registration_proc<-shiny::reactiveVal(NULL);registration_request<-shiny::reactiveVal(NULL)
  ssc_choices<-shiny::reactiveVal(character());ssc_parameters<-shiny::reactiveVal(list());anchor_mode<-shiny::reactiveVal(NULL)


  recompute <- function(){require_integrity();p<-pixels();if(is.null(p))return();res<-fpq_roi_assign(p,cfg());result(res);message(paste("Draft revision.",sum(res$assignment_status=="ambiguous"),"ambiguous pixels; no intensities extracted."))}

  register <- function(p){integrity(list(status="validated",message="Original coordinates and SSC identity validated; region approval is separate"));replay_source(NULL);pixels(p);a<-unique(p$acquisition_id);all<-cfg();for(n in a)if(is.null(all$acquisitions[[n]]))all$acquisitions[[n]]<-defaults();cfg(fpq_roi_registry(all));invalidated(FALSE);shiny::updateSelectInput(session,"acquisition",choices=a,selected=a[1]);approved(FALSE);recompute();shiny::updateRadioButtons(session,"stage",selected="assign")}

  shiny::observeEvent(file_input("ssc"),safe({
    f<-file_input("ssc");invalidated(isTRUE(approved())||invalidated());pixels(NULL);result(NULL);approved(FALSE);clear_view();ssc_choices(character());ssc_parameters(list());if(is.null(f))return()
    ext<-tolower(tools::file_ext(f$name));choices<-"external_table";params<-list(external_table=list(method="External SSC assignments",parameters="Not recorded"))
    if(ext%in%c("rds","rdata")){
      if(!requireNamespace("Cardinal",quietly=TRUE))stop("Cardinal is required");obj<-readRDS(f$datapath)
      if(inherits(obj,"SpatialShrunkenCentroids")){choices<-c("Model 1"="single");params<-list(single=fpq_roi_ssc_parameters(obj))}else{
        compatible<-which(vapply(seq_along(obj),function(i)inherits(obj[[i]],"SpatialShrunkenCentroids"),TRUE));if(!length(compatible))stop("No compatible SSC models found")
        labels<-names(obj);if(is.null(labels))labels<-paste("Model",seq_along(obj));choices<-setNames(as.character(compatible),labels[compatible]);params<-setNames(lapply(compatible,function(i)fpq_roi_ssc_parameters(obj[[i]])),as.character(compatible))
      }
    }
    ssc_choices(choices);ssc_parameters(params);message(paste(length(choices),"SSC model(s) detected; ready to import"))
  }),ignoreNULL=FALSE)
  shiny::observeEvent(input$stage,{if(!identical(input$stage,"assign")&&!is.null(anchor_mode())){anchor_mode(NULL);message(if(isTRUE(approved()))"Assignment approved"else"Anchor placement paused; existing assignments retained")}})
  chosen_model<-function(){choices<-ssc_choices();if(length(choices)==1L)unname(choices[1])else if(length(input$model)&&input$model%in%unname(choices))input$model else if(length(choices))unname(choices[1])else NULL}
  shiny::observeEvent(input$model,{if(!is.null(pixels())&&!identical(provenance()$model,chosen_model())){pixels(NULL);result(NULL);approved(FALSE);clear_view();message("SSC model selection changed; import the selected model before assigning regions")}},ignoreInit=TRUE)
  output$ssc_model_selector<-shiny::renderUI({choices<-ssc_choices();if(length(choices)>1L)shiny::selectInput(session$ns("model"),"Choose SSC segmentation model",choices,selected=unname(choices[1]))})
  output$ssc_model_info<-shiny::renderUI({choices<-ssc_choices();if(!length(choices))return(NULL);parameters<-ssc_parameters()[[chosen_model()]];htmltools::tags$div(class="roi-information",htmltools::tags$strong(paste(length(choices),if(length(choices)==1L)"SSC model detected"else"SSC models detected")),htmltools::tags$p(paste(paste(c(method="Method",k="Clusters",r="Radius",s="Shrinkage",weights="Spatial weights",parameters="Parameters")[names(parameters)],unlist(parameters),sep=" = "),collapse=", ")))})
  output$import_action<-shiny::renderUI({button<-shiny::actionButton(session$ns("import"),"Import data and continue",class="btn-primary roi-wide");if(is.null(map())||!length(ssc_choices())||registration()$status%in%c("running","failed"))button$attribs$disabled<-"disabled";button})


  shiny::observeEvent(input$map,safe({m<-fpq_roi_read_table(input$map$datapath);if("matrix_row_zero_based"%in%names(m)){m$spectrum_index_0based<-m$matrix_row_zero_based;m$acquisition_id<-input$acquisition_name};map(fpq_roi_validate_map(m));registration(list(status="complete",message=paste("Coordinate map validated:",nrow(map()),"spectra; original spectra are required for quantification")));provenance(list(acquisition_map_file_sha256=digest::digest(file=input$map$datapath,algo="sha256"),source_validation="coordinate-map identity only; raw spectra not rehashed by CSV import"));shiny::updateNumericInput(session,"pitch",value=0);invalidated(isTRUE(approved())||invalidated());pixels(NULL);result(NULL);approved(FALSE);clear_view();message(paste(nrow(map()),"original spectra registered"))}))

  for(n in c("imzml","ibd"))local({kind<-n;shinyFiles::shinyFileChoose(input,paste0("pick_",kind),roots=shinyFiles::getVolumes(),session=session);shiny::observeEvent(input[[paste0("pick_",kind)]],{v<-shinyFiles::parseFilePaths(shinyFiles::getVolumes(),input[[paste0("pick_",kind)]]);if(nrow(v))shiny::updateTextInput(session,paste0(kind,"_path"),value=as.character(v$datapath[1]))})})

  shiny::observeEvent(list(input$imzml_path,input$ibd_path),{if(is.null(map()))return();map(NULL);pixels(NULL);result(NULL);approved(FALSE);clear_view();registration(list(status="pending",message="Acquisition paths changed; register the selected files"))},ignoreInit=TRUE)
  shiny::observeEvent(input$read_acquisition,safe({
    old<-registration_proc();if(!is.null(old)&&old$is_alive())stop("Acquisition registration is already running")
    map(NULL);pixels(NULL);result(NULL);approved(FALSE);clear_view();registration(list(status="running",message="Registering acquisition: reading original spectrum identities and coordinates\u2026"));message(registration()$message)
    dest<-tempfile("map-",tmpdir=work,fileext=".csv");request<-list(dest=dest,id=input$acquisition_name,imzml=input$imzml_path,ibd=input$ibd_path)
    registration_request(request);registration_proc(processx::process$new(input$python,c(file.path(repository_root,"tools/spatial_roi_acquisition_map.py"),"--imzml",request$imzml,"--ibd",request$ibd,"--acquisition-id",request$id,"--output",dest),stdout=paste0(dest,".log"),stderr=paste0(dest,".error"),cleanup=TRUE,cleanup_tree=TRUE))
  }))
  shiny::observe({shiny::invalidateLater(300,session);process<-registration_proc();if(is.null(process)||process$is_alive())return();request<-registration_request();registration_proc(NULL)
    tryCatch({if(process$get_exit_status()!=0)stop(paste(readLines(paste0(request$dest,".error"),warn=FALSE),collapse="\n"));if(!identical(request$imzml,input$imzml_path)||!identical(request$ibd,input$ibd_path)||!identical(request$id,input$acquisition_name))stop("Acquisition inputs changed during registration; register them again")
      m<-fpq_roi_validate_map(fpq_roi_read_table(request$dest));meta<-jsonlite::read_json(paste0(request$dest,".source.json"));map(m);provenance(meta);g<-geometry();g[[request$id]]<-list(pitch=if(identical(meta$pixel_step_x_um,meta$pixel_step_y_um))meta$pixel_step_x_um else 0);geometry(g);shiny::updateNumericInput(session,"pitch",value=g[[request$id]]$pitch)
      registration(list(status="complete",message=paste("Registered",request$id,":",format(nrow(m),big.mark=","),"spectra;",diff(range(m$x))+1,"\u00d7",diff(range(m$y))+1,"pixels")));message(paste(nrow(m),"spectra registered without intensity extraction"));shiny::removeNotification("roi-registration-error",session=session);problem(FALSE);shiny::showNotification(registration()$message,type="message")
    },error=function(e){map(NULL);pixels(NULL);result(NULL);approved(FALSE);registration(list(status="failed",message=conditionMessage(e)));problem(TRUE);message(paste("Registration failed:",conditionMessage(e)));shiny::showNotification(message(),id="roi-registration-error",type="error",duration=NULL)})
  })
  output$registration_status<-shiny::renderUI({v<-registration();htmltools::tags$div(class=paste("roi-information roi-registration",v$status),htmltools::tags$strong(paste("Acquisition registration:",v$status)),if(v$status=="running")htmltools::tags$progress(style="width:100%"),htmltools::tags$p(v$message))})


  shiny::observeEvent(input$import,safe({require_integrity();if(registration()$status%in%c("running","failed"))stop("Complete acquisition registration before continuing");shiny::req(map(),file_input("ssc"));f<-file_input("ssc")$datapath;ext<-tolower(tools::file_ext(file_input("ssc")$name));p<-if(ext%in%c("rds","rdata"))fpq_roi_from_rds(f,map(),if(chosen_model()=="single")NULL else chosen_model()) else fpq_roi_join_ssc(map(),fpq_roi_read_table(f));if(ext%in%c("rds","rdata")||all(p$ssc_model_id=="explicit_external_model"))p$ssc_model_id<-paste0(file_input("ssc")$name,"::",chosen_model());provenance(utils::modifyList(provenance(),list(ssc_sha256=digest::digest(file=f,algo="sha256"),model=chosen_model(),ssc_parameters=ssc_parameters()[[chosen_model()]])));register(p)}))

  # Two uploaded files form one transaction. Never validate a new sidecar against an old CSV automatically.
  replay_input_identity <- shiny::reactiveVal(NULL)
  shiny::observeEvent(list(file_input("replay"),file_input("replay_meta")),{
    selected_pair <- list(file_input("replay"),file_input("replay_meta"))
    # Other optional uploads share the file registry. They must not invalidate
    # an unchanged, verified primary assignment pair.
    if(identical(selected_pair,shiny::isolate(replay_input_identity())))return()
    replay_input_identity(selected_pair)
    if(is.null(file_input("replay"))&&is.null(file_input("replay_meta")))return()
    integrity(list(status="pending",message="Assignment files changed; verify the selected pair before approval or execution"))
    approved(FALSE);result(NULL);clear_view();message(integrity()$message)
  },ignoreInit=TRUE)
  output$restore_action<-shiny::renderUI({ready<-!is.null(file_input("replay"))&&!is.null(map())&&(fpq_roi_is_xlsx(file_input("replay")$datapath)||!is.null(file_input("replay_meta")));b<-shiny::actionButton(session$ns("restore_assignment"),"Verify and restore assignment",class="btn-primary");if(!ready)b$attribs$disabled<-"disabled";b})
  restore<-function(){
    shiny::req(file_input("replay"),map());approved(FALSE);result(NULL);clear_view()
    tryCatch({
      file<-file_input("replay")$datapath
      if(!fpq_roi_is_xlsx(file_input("replay")$datapath)){
        if(is.null(file_input("replay_meta")))stop("Select the matching CSV .roi.json sidecar")
        file<-tempfile("replay-",tmpdir=work,fileext=".csv");file.copy(file_input("replay")$datapath,file);file.copy(file_input("replay_meta")$datapath,paste0(file,".roi.json"))
      }
      v<-fpq_roi_replay(file,map(),isTRUE(input$config_replay));v$config<-fpq_roi_registry(v$config);fpq_roi_check_labels(v$pixels,v$config)
      cfg(v$config);invalidated(FALSE);pixels(v$pixels);result(v$pixels);approved(v$approved)
      replay_source(list(name=file_input("replay")$name,sha256=tolower(fpq_hash_file(file_input("replay")$datapath)),assignment_sha256=fpq_roi_hash(v$pixels)))
      if(fpq_roi_is_xlsx(file_input("replay")$datapath)&&"Acquisitions"%in%openxlsx::getSheetNames(file)){info<-fpq_roi_read_table(file,"Acquisitions");g<-geometry();for(i in seq_len(nrow(info)))g[[as.character(info$acquisition_id[i])]]<-list(pitch=if(info$pixel_step_x_um[i]==info$pixel_step_y_um[i])info$pixel_step_x_um[i] else 0);geometry(g)}
      integrity(list(status="verified",message=if(isTRUE(input$config_replay))"Exact assignment replay verified against original spectrum map."else"Assignment and acquisition checksums verified; configuration replay not requested."));problem(FALSE)
      # A prior error is resolved only by a successful complete integrity check.
      shiny::removeNotification("roi-assignment-integrity",session=session)
      shiny::updateRadioButtons(session,"stage",selected="assign");shiny::updateSelectInput(session,"acquisition",choices=unique(v$pixels$acquisition_id),selected=v$pixels$acquisition_id[1]);message(integrity()$message)
    },error=function(e){integrity(list(status="failed",message=conditionMessage(e)));problem(TRUE);approved(FALSE);result(NULL);clear_view();message(paste("Assignment integrity FAILED:",conditionMessage(e)));shiny::showNotification(paste("Assignment integrity FAILED:",conditionMessage(e)),id="roi-assignment-integrity",type="error",duration=NULL)})
  }
  shiny::observeEvent(input$restore_assignment,restore())
  output$integrity_status<-shiny::renderUI({v<-integrity();htmltools::tags$div(class=paste("roi-information",if(!integrity_ok())"roi-conflict error"else""),htmltools::tags$strong(paste("Current input session \u00b7 assignment integrity:",v$status)),htmltools::tags$p(v$message),if(!is.null(replay_source()))htmltools::tags$details(htmltools::tags$summary("Verified source details"),htmltools::tags$small(paste(if(v$status=="verified")"Verified source:"else"Last verified source (not the pending files):",replay_source()$name,"\u00b7 membership SHA-256:",replay_source()$assignment_sha256))))})

  shiny::observeEvent(list(input$acquisition,cfg()),{shiny::req(pixels());p<-pixels();a<-current();shiny::req(a%in%names(cfg()$acquisitions));cl<-sort(unique(p$cluster[p$acquisition_id==a]));shiny::freezeReactiveValue(input,"clusters");shiny::updateCheckboxGroupInput(session,"clusters",choiceNames=lapply(cl,function(k)htmltools::tagList(htmltools::tags$span(class="roi-specimen-dot",style=paste0("background:",fpq_roi_ui_color(paste0("cluster:",k)))),paste("Cluster",k))),choiceValues=cl,selected=unlist(getcfg(a)$selected_clusters));c<-getcfg(a);names<-unique(c(as.character(unlist(c$specimen_names)),vapply(c$anchors %||% list(),function(q)q$region,"")));shiny::updateSelectInput(session,"specimen",choices=setNames(names,fpq_roi_display(names,c)),selected=if((input$specimen %||% "")%in%names)input$specimen else if(length(names))names[1] else "");g<-geometry()[[a]];if(!is.null(g))shiny::updateNumericInput(session,"pitch",value=g$pitch)})

  shiny::observeEvent(input$clusters_edit,{shiny::req(pixels());e<-input$clusters_edit;if(!identical(e$acquisition,current()))return();c<-getcfg();s<-as.character(unlist(e$values));if(!identical(sort(s),sort(as.character(unlist(c$selected_clusters))))){c$selected_clusters<-s;updatecfg(c)}},ignoreNULL=FALSE)

  anchor <- function(x,y,z,region=NULL){shiny::req(pixels());a<-current();p<-pixels();if(!any(p$acquisition_id==a&p$x==x&p$y==y&p$z==z))stop("No acquired pixel at this coordinate");at<-which(p$acquisition_id==a&p$x==x&p$y==y&p$z==z);if(!p$cluster[at]%in%as.character(unlist(getcfg()$selected_clusters)))stop("Click inside a selected SSC cluster");name<-trimws(region %||% input$specimen);if(!nzchar(name))stop("Specimen name required");pitch<-current_pitch(a);side<-if(is.finite(pitch)&&pitch>0)input$anchor_um/pitch else input$anchor_pixels;if(!is.finite(side)||side<1)stop("Anchor must span at least one pixel");half<-side/2;c<-getcfg();c$anchors<-c(c$anchors,list(list(region=name,acquisition_id=a,x_min=x-half,x_max=x+half,y_min=y-half,y_max=y+half,z_min=z,z_max=z,minimum_overlap=input$minimum,clicked_x=x,clicked_y=y,clicked_z=z,anchor_size_units=if(pitch>0)"um" else "pixel",requested_side_um=if(pitch>0)input$anchor_um else NULL,requested_side_pixels=side,pixel_pitch_um=pitch)));shiny::updateNumericInput(session,"anchor_x",value=x);shiny::updateNumericInput(session,"anchor_y",value=y);shiny::updateNumericInput(session,"anchor_z",value=z);updatecfg(c);message(paste("Anchor placed for",fpq_roi_display(name,c),"\u2014 assigned pixel counts updated"));shiny::showNotification(message(),type="message")}

  separator <- function(value){c<-getcfg();c$boundaries<-c(c$boundaries,list(list(axis=input$axis,value=value,band=input$band)));updatecfg(c)}

  shiny::observeEvent(input$viewer_event,safe({e<-input$viewer_event;if(e$type=="click"){if(input$tool=="anchor"){if(is.null(anchor_mode()))stop("Choose Place anchor on a specimen card first");anchor(e$x,e$y,e$z,region=anchor_mode())}else separator(if(input$axis=="x")e$x else e$y)}}))

  shiny::observeEvent(input$numerical_anchor,safe(anchor(input$anchor_x,input$anchor_y,input$anchor_z)))

  shiny::observeEvent(input$numerical_separator,safe(separator(input$boundary_value)))

  shiny::observeEvent(input$clear_anchors,{c<-getcfg();c$anchors<-list();updatecfg(c)})

  shiny::observeEvent(input$clear_boundaries,{c<-getcfg();c$boundaries<-list();updatecfg(c)})

  shiny::observeEvent(input$fit,session$sendCustomMessage("fpq-roi-reset",list(id=session$ns("viewer"))))

  shiny::observe({p<-result();shiny::req(p);a<-current();p<-p[p$acquisition_id==a,,drop=FALSE];if(!nrow(p))return();planes<-sort(unique(p$z));plane<-suppressWarnings(as.numeric(input$plane));if(length(plane)!=1||is.na(plane)||!plane%in%planes)plane<-planes[1];key<-paste(a,paste(planes,collapse=","),sep="|");if(!identical(key,plane_choices_key)){plane_choices_key<<-key;shiny::updateSelectInput(session,"plane",choices=planes,selected=plane)};p<-p[p$z==plane,,drop=FALSE];session$sendCustomMessage("fpq-roi-data",list(id=session$ns("viewer"),acquisition_id=a,x=p$x,y=p$y,z=p$z,index=p$spectrum_index_0based,cluster=p$cluster,region=p$experimental_region,status=p$assignment_status,anchors=getcfg(a)$anchors,boundaries=getcfg(a)$boundaries,region_colors=as.list(setNames(vapply(getcfg(a)$specimens,function(s)s$color,""),vapply(getcfg(a)$specimens,function(s)s$key,""))),region_names=as.list(fpq_roi_label_map(getcfg(a))),pitch=current_pitch(a)))})

  shiny::observeEvent(input$approve,safe({require_integrity();p<-result();shiny::req(p);if(any(p$assignment_status=="ambiguous"))stop("Resolve shared-component ambiguity before approval");if(!any(p$assignment_status=="assigned"))stop("No specimen pixels assigned");approved(TRUE);integrity(list(status="approved",message="Current specimen regions approved; original-coordinate and restored-source integrity checks retained"));invalidated(FALSE);message(paste("Approved assignment-only revision:",fpq_roi_hash(p)));shiny::updateRadioButtons(session,"stage",selected="quant")}))



  displayed<-shiny::reactive({p<-result();if(is.null(p))return(NULL);p[p$acquisition_id==current(),,drop=FALSE]})

  specimen_names<-shiny::reactive({c<-getcfg();unique(c(as.character(unlist(c$specimen_names)),vapply(c$anchors %||% list(),function(q)q$region,"")))})

  number<-function(n)format(n,big.mark=",",scientific=FALSE,trim=TRUE)

  select_specimen<-function(name){shiny::updateSelectInput(session,"specimen",choices=setNames(names(fpq_roi_label_map(getcfg())),unname(fpq_roi_label_map(getcfg()))),selected=name);shiny::updateSelectInput(session,"tool",selected="anchor");session$sendCustomMessage("fpq-roi-pan",list(id=session$ns("viewer"),enabled=FALSE));anchor_mode(name);message(paste("Click inside",fpq_roi_display(name,getcfg()),"to place an anchor"))}

  shiny::observeEvent(input$add_specimen,{shiny::showModal(shiny::modalDialog(title="Add specimen",shiny::textInput(session$ns("new_specimen_name"),"Experimental specimen name"),footer=htmltools::tagList(shiny::modalButton("Cancel"),shiny::actionButton(session$ns("save_specimen"),"Add specimen",class="btn-primary"))))})

  shiny::observeEvent(input$save_specimen,safe({name<-trimws(input$new_specimen_name);if(!nzchar(name))stop("Enter a specimen name");c<-getcfg();name<-fpq_roi_name(name,unname(fpq_roi_label_map(c)));if(length(c$specimens)>=24)stop("At most 24 specimens per acquisition");key<-fpq_id("region");c$specimen_names<-unique(c(specimen_names(),key));c$specimens<-c(c$specimens,list(list(key=key,id=key,name=name,condition="",biological_specimen_id="",color=unname(fpq_roi_region_colors(seq_len(length(c$specimens)+1))[[length(c$specimens)+1]]))));metadata_config(c);select_specimen(key);shiny::removeModal()}))

  shiny::observeEvent(input$select_specimen,select_specimen(input$select_specimen$value))

  editing<-shiny::reactiveVal(integer())

  shiny::observeEvent(input$edit_specimen,safe({name<-input$edit_specimen$value;anchor_mode(NULL);shiny::updateSelectInput(session,"specimen",selected=name);c<-getcfg();idx<-which(vapply(c$anchors %||% list(),function(q)identical(q$region,name),TRUE));if(!length(idx))return();editing(idx)

    fields<-lapply(seq_along(idx),function(j){a<-c$anchors[[idx[j]]];htmltools::tags$div(style="border-bottom:1px solid #dbe5ef;padding:10px 0",htmltools::tags$h4(paste("Anchor",j)),shiny::fluidRow(lapply(c("x_min","x_max","y_min","y_max","z_min","z_max"),function(k)shiny::column(4,shiny::numericInput(session$ns(paste0("edit_",j,"_",k)),k,a[[k]] %||% if(grepl("z_",k))1 else 0)))),shiny::numericInput(session$ns(paste0("edit_",j,"_minimum")),"Minimum overlap",a$minimum_overlap %||% 10,min=1),shiny::checkboxInput(session$ns(paste0("edit_",j,"_remove")),"Remove this anchor",FALSE))})

    shiny::showModal(shiny::modalDialog(title=paste("Edit anchors:",fpq_roi_display(name,c)),htmltools::tags$p("Exact coordinate bounds are recorded. Saving changes invalidates approval."),fields,size="l",footer=htmltools::tagList(shiny::modalButton("Cancel"),shiny::actionButton(session$ns("save_anchor_edits"),"Save anchors",class="btn-primary"))))}))

  shiny::observeEvent(input$save_anchor_edits,safe({c<-getcfg();idx<-editing();remove<-integer();for(j in seq_along(idx)){if(isTRUE(input[[paste0("edit_",j,"_remove")]])){remove<-c(remove,idx[j]);next};a<-c$anchors[[idx[j]]];for(k in c("x_min","x_max","y_min","y_max","z_min","z_max"))a[[k]]<-input[[paste0("edit_",j,"_",k)]];a$minimum_overlap<-input[[paste0("edit_",j,"_minimum")]];a$edited_bounds<-TRUE;c$anchors[[idx[j]]]<-a};c$specimen_names<-specimen_names();if(length(remove))c$anchors<-c$anchors[-remove];updatecfg(c);shiny::removeModal()}))

  output$specimen_cards<-shiny::renderUI({p<-displayed();names<-specimen_names();if(!length(names))return(htmltools::tags$p(class="roi-help","Add a specimen, then click safely inside its chemical domain."));htmltools::tagList(lapply(names,function(name){n<-if(is.null(p))0L else sum(p$experimental_region==name&p$assignment_status=="assigned");anchors<-sum(vapply(getcfg()$anchors %||% list(),function(a)identical(a$region,name),TRUE));htmltools::tags$div(class=paste("roi-specimen-card",if(identical(name,anchor_mode() %||% input$specimen))"active" else ""),htmltools::tags$button(type="button",class="roi-specimen-title",`data-roi-input`=session$ns("select_specimen"),`data-roi-value`=name,htmltools::tags$span(class="roi-specimen-dot",style=paste0("background:",getcfg()$specimens[[match(name,vapply(getcfg()$specimens,function(s)s$key,""))]]$color)),fpq_roi_display(name,getcfg())),htmltools::tags$div(class="roi-specimen-count",paste(number(n),"pixels")),htmltools::tags$button(type="button",class="roi-edit-anchor",`data-roi-input`=session$ns("select_specimen"),`data-roi-value`=name,if(anchors)"Add another anchor"else"Place anchor"),if(anchors)htmltools::tags$button(type="button",class="roi-edit-anchor",`data-roi-input`=session$ns("edit_specimen"),`data-roi-value`=name,paste("Edit existing anchors (",anchors,")",sep="")),htmltools::tags$button(type="button",class="roi-edit-anchor",`data-roi-input`=session$ns("rename_specimen"),`data-roi-value`=name,"Rename / metadata"),htmltools::tags$small(class="roi-specimen-state",if(!anchors)"Needs anchor"else if(any(p$assignment_status=="ambiguous"))"Review conflicts"else if(!integrity_ok())"Integrity verification required"else if(approved())"Assignment approved"else"Draft assignment"))}))})

  output$anchor_instruction<-shiny::renderUI({name<-anchor_mode();if(is.null(name))return(NULL);htmltools::tags$div(class="roi-anchor-instruction",shiny::icon("crosshairs"),paste("Click inside",fpq_roi_display(name,getcfg()),"to place an anchor"),htmltools::tags$small("Original SSC map. Existing anchors remain unchanged."))})
  shiny::observe({session$sendCustomMessage("fpq-roi-anchor-mode",list(id=session$ns("viewer"),active=!is.null(anchor_mode())&&identical(input$tool,"anchor")))})
  output$acquisition_info<-shiny::renderUI({p<-pixels();if(is.null(p))return(htmltools::tags$span(class="roi-help","Import data first"));p<-p[p$acquisition_id==current(),];if(!nrow(p))return(NULL);w<-diff(range(p$x))+1;h<-diff(range(p$y))+1;htmltools::tags$div(class="roi-acquisition-info",paste(w,"\u00d7",h,"pixels"),htmltools::tags$br(),if(current_pitch()>0)paste("Resolution:",current_pitch(),"\u00b5m")else"Physical resolution not registered",htmltools::tags$br(),paste(number(nrow(p)),"acquired spectra"))})

  output$assignment_summary<-shiny::renderUI({p<-displayed();n<-if(is.null(p))0L else nrow(p);assigned<-if(n)sum(p$assignment_status=="assigned")else 0L;htmltools::tags$div(class="roi-summary-grid",htmltools::tags$div(class="roi-summary-card",htmltools::tags$span("Assigned pixels"),htmltools::tags$strong(number(assigned)),htmltools::tags$small(if(n)paste0(formatC(assigned/n*100,format="f",digits=1),"% of acquisition")else"Import an acquisition")),htmltools::tags$div(class="roi-summary-card",htmltools::tags$span("Other pixels"),htmltools::tags$strong(number(n-assigned)),htmltools::tags$small("Retained in dataset")))})

  output$conflict_indicator<-shiny::renderUI({p<-displayed();n<-if(is.null(p))0L else sum(p$assignment_status=="ambiguous");htmltools::tags$div(class=paste("roi-conflict",if(n)"error"else""),shiny::icon(if(n)"exclamation-circle"else"check-circle"),if(n)paste(number(n),"conflicting pixels \u2014 add an explicit separator or revise anchors.")else"No conflicting assignments")})

  output$approve_action<-shiny::renderUI({p<-result();ok<-integrity_ok()&&!is.null(p)&&any(p$assignment_status=="assigned")&&!any(p$assignment_status=="ambiguous");button<-shiny::actionButton(session$ns("approve"),if(approved())"Regions approved \u2014 continue"else"Approve regions and continue",class="btn-primary roi-approve");if(!ok)button$attribs$disabled<-"disabled";button})

  output$quant_region_summary<-shiny::renderUI({p<-displayed();if(is.null(p))return(htmltools::tags$p("No assignment loaded"));names<-unique(p$experimental_region[p$assignment_status=="assigned"]);htmltools::tagList(lapply(names,function(name)htmltools::tags$div(class="roi-specimen-card",htmltools::tags$strong(fpq_roi_display(name,getcfg())),htmltools::tags$div(class="roi-specimen-count",paste(number(sum(p$experimental_region==name)),"pixels")))))})

  output$quantification_status<-shiny::renderUI({htmltools::tags$div(class="roi-information",htmltools::tags$h4(if(approved())"Assignment revision approved"else"Assignment approval required"),htmltools::tags$p(if(approved())"The validated-array aggregation worker is available through the R service and CLI. No regional intensity run has been launched from this assignment session."else"Return to Assign regions and review the regions before continuing."))})

  output$results_approval<-shiny::renderUI({p<-result();htmltools::tags$div(class="roi-information",htmltools::tags$h4(if(approved())"Approved assignment revision"else"Draft assignment revision"),htmltools::tags$p(if(is.null(p))"No assignment results"else paste(number(nrow(p)),"acquired spectra retained; canonical SHA-256:")),if(!is.null(p))htmltools::tags$code(fpq_roi_hash(p)))})

  output$results_configuration<-shiny::renderText(jsonlite::toJSON(cfg(),auto_unbox=TRUE,pretty=TRUE))

  shiny::observeEvent(input$return_assign,shiny::updateRadioButtons(session,"stage",selected="assign"))

  shiny::observeEvent(input$results_edit,shiny::updateRadioButtons(session,"stage",selected="assign"))

  shiny::observeEvent(input$view_results,shiny::updateRadioButtons(session,"stage",selected="results"))


  shiny::observeEvent(input$show_anchors_both,session$sendCustomMessage("fpq-roi-view",list(id=session$ns("viewer"),show_anchors_both=isTRUE(input$show_anchors_both))),ignoreNULL=FALSE)
  renaming<-shiny::reactiveVal(NULL)
  shiny::observeEvent(input$rename_specimen,{key<-input$rename_specimen$value;c<-getcfg();j<-match(key,vapply(c$specimens,function(s)s$key,""));s<-c$specimens[[j]];renaming(key);shiny::showModal(shiny::modalDialog(title="Specimen metadata",shiny::textInput(session$ns("rename_name"),"Display name",s$name),shiny::textInput(session$ns("rename_condition"),"Condition (optional; separate from specimen identity)",s$condition),shiny::textInput(session$ns("rename_biological"),"Biological specimen identifier (optional)",s$biological_specimen_id),htmltools::tags$p("Renaming preserves anchors, pixel membership and assignment approval."),footer=htmltools::tagList(shiny::modalButton("Cancel"),shiny::actionButton(session$ns("save_rename"),"Save specimen metadata",class="btn-primary"))))})
  shiny::observeEvent(input$save_rename,safe({cfg(fpq_roi_rename(cfg(),current(),renaming(),input$rename_name,input$rename_condition,input$rename_biological));select_specimen(renaming());shiny::removeModal()}))
  output$progress<-shiny::renderUI({st<-fpq_roi_progress(!is.null(pixels()),!is.null(result()),approved(),!is.null(result())&&any(result()$assignment_status=="ambiguous"),invalidated(),problem(),!is.null(map())||!is.null(file_input("ssc")));es<-execution$state();if(es$status=="complete"&&identical(input$stage,"results")){st[]<-"complete"};if(es$status=="running"){st$quant<-"progress";st$results<-"not_started"}else if(es$status=="complete"){st$quant<-"complete";st$results<-"complete"}else if(es$status%in%c("failed","cancelled")){st$quant<-"attention";st$results<-"not_started"}else st$results<-"not_started";labels<-c(not_started="Not started",progress="In progress",complete="Completed",attention="Requires attention",invalidated="Invalidated by upstream changes");htmltools::tags$div(class="roi-progress-status",lapply(names(st),function(k)htmltools::tags$span(class=paste("roi-progress-badge",st[[k]]),`data-stage`=k,`data-state`=st[[k]],if(k=="results"&&st[[k]]=="complete")"Regional results ready"else if(k=="quant"&&st[[k]]=="not_started")"Not started"else labels[[st[[k]]]])))})
  output$project_status<-shiny::renderUI({p<-project();validation<-if(is.null(state))list()else state$validations();htmltools::tags$details(class="roi-project-context",htmltools::tags$summary(if(is.null(p))"Session-only assignment \u00b7 no project open"else paste("Project:",p$manifest$project_name)),htmltools::tags$p(paste("Global full-pixel project validation:",if(!length(validation))"not performed"else validation$readiness,". Regional assignment:",if(approved())"approved"else"not approved",paste0(". Regional quantification: ",execution$state()$status,"."))),htmltools::tags$p("These are independent scopes. Assignment approval does not validate the full scientific workflow or create an active quantification run."))})
  shiny::observe({c<-getcfg();s<-c$specimens %||% list();choices<-setNames(vapply(s,function(x)x$id,""),vapply(s,function(x)x$name,""));shiny::updateSelectInput(session,"numerator",choices=choices,selected=shiny::isolate(input$numerator));shiny::updateSelectInput(session,"reference",choices=choices,selected=shiny::isolate(input$reference))})
  shiny::observeEvent(input$add_comparison,safe({shiny::req(input$numerator,input$reference);if(identical(input$numerator,input$reference))stop("Numerator and reference must be different specimens");c<-getcfg();if(any(vapply(c$comparisons %||% list(),function(x)identical(x$numerator_region_id,input$numerator)&&identical(x$reference_region_id,input$reference),TRUE)))stop("This comparison is already listed");c$comparisons<-c(c$comparisons %||% list(),list(list(id=fpq_id("comparison"),numerator_region_id=input$numerator,reference_region_id=input$reference)));metadata_config(c)}))
  shiny::observeEvent(input$remove_comparison,safe({c<-getcfg();c$comparisons<-Filter(function(x)!identical(x$id,input$remove_comparison$value),c$comparisons %||% list());metadata_config(c)}))
  output$comparison_list<-shiny::renderUI({c<-getcfg();m<-setNames(vapply(c$specimens %||% list(),function(s)s$name,""),vapply(c$specimens %||% list(),function(s)s$id,""));htmltools::tags$ul(lapply(c$comparisons %||% list(),function(x)htmltools::tags$li(paste(m[[x$numerator_region_id]],"versus",m[[x$reference_region_id]]),htmltools::tags$button(type="button",class="roi-edit-anchor",`data-roi-input`=session$ns("remove_comparison"),`data-roi-value`=x$id,"Remove"))))})
  shiny::observeEvent(input$save_project,safe({shiny::req(result());p<-project();if(is.null(p))stop("Open or create a project before saving a project checkpoint");saved<-fpq_roi_save_checkpoint(p,result(),cfg(),provenance(),approved(),view_settings());state$project(saved$project);message(paste("Assignment checkpoint saved to project:",basename(saved$path)))}))
  shiny::observeEvent(input$load_project,safe({p<-project();if(is.null(p))stop("Open a project first");shiny::req(map());d<-fpq_project_paths(p$root)$snapshots;files<-list.files(d,pattern="^roi-.*\\.json$",full.names=TRUE);if(!length(files))stop("No saved ROI checkpoint");record<-fpq_read_json(tail(sort(files),1));file<-file.path(d,record$workbook);if(!identical(fpq_hash_file(file),record$workbook_sha256))stop("Project checkpoint file checksum mismatch");v<-fpq_roi_replay(file,map(),TRUE);v$config<-fpq_roi_registry(v$config);fpq_roi_check_labels(v$pixels,v$config);cfg(v$config);pixels(v$pixels);result(v$pixels);approved(v$approved);invalidated(FALSE);shiny::updateSelectInput(session,"acquisition",choices=unique(v$pixels$acquisition_id));shiny::updateRadioButtons(session,"stage",selected="assign");integrity(list(status="verified",message="Project checkpoint and exact membership replay verified"));shiny::removeNotification("roi-assignment-integrity",session=session);message(integrity()$message)}))


  feature_registrations<-shiny::reactive({if(is.null(state))return(list());c<-state$configuration();from_config<-c$mzmine_registrations %||% list();from_session<-state$mzmine_files() %||% list();utils::modifyList(from_config,from_session)})
  shiny::observe({registrations<-feature_registrations();modes<-names(Filter(function(x)identical(x$status,"PASS"),registrations));a<-toupper(current());selected<-if(a%in%modes)a else if(shiny::isolate(input$feature_ion_mode %||% "")%in%modes)shiny::isolate(input$feature_ion_mode)else if(length(modes)==1)modes[1]else"";shiny::updateSelectInput(session,"feature_ion_mode",choices=c("Select registered mode"="",setNames(modes,modes)),selected=selected)})
  feature_catalog<-shiny::reactive({mode<-input$feature_ion_mode;if(is.null(mode)||!nzchar(mode))return(NULL);fpq_roi_feature_catalog(feature_registrations(),mode)})
  feature_plan<-shiny::reactive({catalog<-feature_catalog();if(is.null(catalog))return(NULL);fpq_roi_select_features(catalog,input$feature_selection %||% "annotated")})
  output$registered_feature_source<-shiny::renderUI({regs<-feature_registrations();htmltools::tags$div(class="roi-information",htmltools::tags$strong("Registered MZmine feature sources"),if(!length(regs))htmltools::tags$p("No registered source \u2014 import and confirm mapping in MZmine Feature List")else lapply(names(regs),function(mode){v<-regs[[mode]];htmltools::tags$div(htmltools::tags$p(paste(mode,"\u2014",v$status,"\u2014",basename(v$path))),htmltools::tags$details(htmltools::tags$summary("Source location"),htmltools::tags$code(v$path,style="overflow-wrap:anywhere"))) }))})
  output$feature_counts<-shiny::renderUI({plan<-tryCatch(feature_plan(),error=function(e)e);if(inherits(plan,"error"))return(htmltools::tags$p(class="roi-conflict error",conditionMessage(plan)));if(is.null(plan))return(htmltools::tags$p(class="roi-help","Import and confirm a MZmine feature list in the existing MZmine section."));m<-attr(plan,"selection");htmltools::tags$div(class="roi-information",htmltools::tags$strong(paste(number(m$selected),"selected")),htmltools::tags$p(paste(number(m$available),"available imported features")),htmltools::tags$p(paste(number(m$annotated),"annotated features")),htmltools::tags$small("Counts read from the registered list; independent of ROI pixel membership."))})
  shiny::observe({plan<-tryCatch(feature_plan(),error=function(e)NULL);if(is.null(plan))return();m<-attr(plan,"selection");record<-list(option=m$option,ion_mode=input$feature_ion_mode,available=m$available,annotated=m$annotated,selected=m$selected,selected_identity_sha256=m$selected_identity_sha256,registered_source=m$source);all<-shiny::isolate(cfg());if(!identical(all$feature_selection,record)){all$feature_selection<-record;cfg(all)}})
  output$feature_preview<-shiny::renderTable({p<-feature_plan();if(is.null(p))return(NULL);fpq_roi_readable_table(utils::head(p[,c("display_label","original_feature_id","target_mz","ion_mode","annotation_status")],8))},digits=8)
  output$selected_features<-shiny::downloadHandler(filename=function()paste0("Registered_",input$feature_ion_mode,"_",input$feature_selection,"_Features.csv"),content=function(file){plan<-feature_plan();shiny::req(plan);encoded<-plan;encoded$target_mz<-sprintf("%.17g",plan$target_mz);fpq_roi_write_csv_utf8(encoded,file,row.names=FALSE,na="")})

  output$status<-shiny::renderText(message());output$configuration<-shiny::renderText(jsonlite::toJSON(cfg(),auto_unbox=TRUE,pretty=TRUE))

  output$counts<-shiny::renderTable({p<-result();if(is.null(p))return(NULL);p<-fpq_roi_label_pixels(p,cfg());display<-ifelse(nzchar(p$specimen_name),p$specimen_name,ifelse(nzchar(p$experimental_region),p$experimental_region,p$assignment_status));d<-subset(as.data.frame(table(Acquisition=p$acquisition_id,Specimen=display),stringsAsFactors=FALSE),Freq>0);names(d)[3]<-"Pixels";d$Pixels<-number(d$Pixels);d})

  output$export<-shiny::downloadHandler(filename=function()"Supplementary_Data_SSC_Pixel_Assignments.xlsx",content=function(file){shiny::req(result());fpq_roi_export(file,fpq_roi_label_pixels(result(),cfg()),cfg(),utils::modifyList(provenance(),list(software=fpq_roi_software_provenance(repository_root),view_settings=view_settings(),geometry=geometry())),approved())})

  output$export_csv<-shiny::downloadHandler(filename=function()"Spatial_ROI_Assignments_CSV.zip",content=function(file){shiny::req(result());dir<-tempfile("csv-",tmpdir=work);dir.create(dir);csv<-file.path(dir,"Pixel_Assignments.csv");fpq_roi_export(csv,fpq_roi_label_pixels(result(),cfg()),cfg(),utils::modifyList(provenance(),list(software=fpq_roi_software_provenance(repository_root),view_settings=view_settings(),geometry=geometry())),approved());zip::zipr(file,c("Pixel_Assignments.csv","Pixel_Assignments.csv.roi.json"),root=dir)})

  output$ssc_export<-shiny::downloadHandler(filename=function()"SSC_Pixel_Assignments.xlsx",content=function(file){shiny::req(pixels());fpq_roi_export_ssc(file,pixels(),utils::modifyList(provenance(),list(software=fpq_roi_software_provenance(repository_root),view_settings=view_settings(),geometry=geometry())))})

  execution<-fpq_roi_execution_server(input,output,session,list(
    map=map,result=result,cfg=cfg,approved=approved,provenance=provenance,integrity_ok=integrity_ok,require_integrity=require_integrity,
    getcfg=getcfg,current=current,feature_plan=feature_plan,feature_registrations=feature_registrations,
    project=project,work=work,repository_root=repository_root,message=message,files=files,geometry=geometry))

 })

}

