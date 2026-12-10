# User-facing formula workbook. The backend remains authoritative.
fpq_roi_export_workbook <- function(r,path,reference=NULL,python="python",repository_root=fpq_repo_root()) {
 path<-file.path(normalizePath(dirname(path),winslash="/",mustWork=TRUE),basename(path))
 replay<-file.path(dirname(path),paste0(tools::file_path_sans_ext(basename(path)),"_Replay_Inputs"))
 if(file.exists(path)||dir.exists(replay))stop("Workbook or replay export already exists; choose a different filename")
 stage<-tempfile(".roi_export_",tmpdir=dirname(path));dir.create(stage)
 if(!startsWith(normalizePath(stage,winslash="/"),paste0(normalizePath(dirname(path),winslash="/"),"/")))stop("Invalid export staging directory")
 result<-fpq_roi_write_scientific_workbook(r,file.path(stage,basename(path)),reference,python,repository_root)
 if(file.exists(path)||dir.exists(replay))stop("Export destination was created by another operation; staged export retained")
 if(!file.rename(result$replay_directory,replay))stop("Could not finalize compatible replay inputs; staged export retained")
 if(!file.rename(result$path,path)){file.rename(replay,result$replay_directory);stop("Could not finalize workbook; staged export retained")}
 result$path<-path;result$replay_directory<-replay;result
}
fpq_roi_portable <- function(x,key="") {
 if(is.list(x)){out<-x;for(i in seq_along(x))out[i]<-list(fpq_roi_portable(x[[i]],if(!is.null(names(x)))names(x)[i]else key));return(out)}
 is_path<-grepl("path|directory|folder|root|^imzml$|^ibd$|^file$",key,ignore.case=TRUE)
 if(is.character(x)&&is_path)return(vapply(x,function(v)if(!is.na(v)&&grepl("^[A-Za-z]:[/\\\\]|^/|^\\\\\\\\",v))basename(gsub("\\\\","/",v))else v,"",USE.NAMES=FALSE))
 x
}
fpq_roi_excel_values <- function(d) {
 for(k in names(d))if(is.numeric(d[[k]])&&any(!is.finite(d[[k]])&!is.na(d[[k]]))) {
  v<-d[[k]];d[[k]]<-lapply(v,function(x)if(is.na(x))NA else if(is.infinite(x))if(x>0)"+Inf"else"-Inf"else x)
 }
 d
}
fpq_roi_complete_sums <- function(r,work,python="python",repository_root=fpq_repo_root()) {
 if(all(c("intensity_sum","intensity_scale","scaled_intensity_sum")%in%names(r$intensities)))return(r)
 # Historical results did not persist sums. Aggregate their immutable pixel arrays
 # into a separate export cache; never reconstruct sums from regional means.
 dest<-tempfile("export-sums-",tmpdir=work);job<-file.path(work,paste0(basename(dest),".json"))
 fpq_atomic_write_json(r$manifest$job$regional,job)
 fpq_roi_quantify_arrays(job,dest,python,repository_root)
 d<-fpq_roi_read_csv_utf8(file.path(dest,"Regional_Molecular_Intensities.csv"),check.names=FALSE,stringsAsFactors=FALSE)
 key<-function(x)paste(x$variant,x$normalization,x$feature_id,x$region_id,sep="\034")
 j<-match(key(r$intensities),key(d));if(anyNA(j)||anyDuplicated(key(d)))stop("Supplemental intensity-sum identity mismatch")
 for(k in c("arithmetic_mean","valid_pixels","positive_pixels","zero_pixels","invalid_pixels"))if(!isTRUE(all.equal(r$intensities[[k]],d[[k]][j],tolerance=0,check.attributes=FALSE)))stop("Historical aggregation changed: ",k)
 for(k in c("intensity_sum","intensity_scale","scaled_intensity_sum"))r$intensities[[k]]<-d[[k]][j]
 r$sum_provenance<-jsonlite::read_json(file.path(dest,"Run_Manifest.json"));r
}
# Excel structured-reference escaping; display specimen names are never rewritten.
fpq_roi_excel_column <- function(x) {
 for(k in c("'","[","]","#","@"))x<-gsub(k,paste0("'",k),x,fixed=TRUE)
 x
}
fpq_roi_export_count_check <- function(d) {
 for(k in c("positive_pixels","zero_pixels","valid_pixels","invalid_pixels","regional_pixels"))if(any(!is.finite(d[[k]])|d[[k]]<0|d[[k]]!=floor(d[[k]])))stop("Invalid export pixel counts: ",k)
 if(any(d$positive_pixels+d$zero_pixels!=d$valid_pixels))stop("Positive plus zero pixels do not equal backend valid pixels")
 if(any(d$valid_pixels+d$invalid_pixels!=d$regional_pixels))stop("Valid plus invalid pixels do not equal assigned pixels")
 invisible(TRUE)
}
fpq_roi_excel_numeric_check <- function(x) {
 for(v in x)if(is.numeric(v)&&any(is.finite(v)&v!=0&abs(v)<.Machine$double.xmin))stop("Excel cannot represent finite subnormal numbers without underflow. Original backend results are unchanged; use the complete numerical records for these exceptional values.")
 invisible(TRUE)
}
fpq_roi_write_scientific_workbook <- function(r,path,reference=NULL,python="python",repository_root=fpq_repo_root()) {
 if(file.exists(path))stop("Export file already exists; choose a different filename")
 primary<-r$manifest$job$ui_settings$normalization %||% "TIC"
 if(!primary%in%c("RAW","TIC"))stop("Unsupported primary intensity representation")
 if(!all(c("intensity_sum","intensity_scale","scaled_intensity_sum")%in%names(r$intensities)))stop("Actual pixel-intensity sums are required")
 if(!is.null(reference)&&(!isTRUE(reference$confirmed)||!identical(reference$normalization,primary)))stop("Validate the independent normalization and comparison direction before export")
 fpq_roi_excel_numeric_check(r$intensities);fpq_roi_excel_numeric_check(r$effects);if(!is.null(reference))fpq_roi_excel_numeric_check(reference$data)
 fpq_roi_export_count_check(r$intensities)
 wb<-openxlsx::createWorkbook();openxlsx::modifyBaseFont(wb,fontName="Arial",fontSize=10)
 sheets<-c("Regional Quantification","Calculation Data",if(!is.null(reference))"Correspondence","Pixel Assignments","Analysis Settings")
 for(n in sheets)openxlsx::addWorksheet(wb,n,gridLines=FALSE)
 cache<-setNames(lapply(sheets,function(x)list()),as.character(seq_along(sheets)))
 header<-openxlsx::createStyle(textDecoration="bold",fontColour="#17324D",fgFill="#E8EEF4",halign="center",valign="center",wrapText=TRUE,border="bottom",borderColour="#A9BACB")
 section<-openxlsx::createStyle(textDecoration="bold",fontSize=11,fgFill="#F1F4F7",valign="center")
 number<-openxlsx::createStyle(numFmt="0.000000",halign="right",valign="center")
 sci<-openxlsx::createStyle(numFmt="0.000000E+00",halign="right",valign="center")
 integer<-openxlsx::createStyle(numFmt="#,##0",halign="right",valign="center")
 mzstyle<-openxlsx::createStyle(numFmt="0.00000",halign="right",valign="center")
 textstyle<-openxlsx::createStyle(numFmt="@",valign="center")
 cell<-function(col,row)paste0(openxlsx::int2col(col),row)
 refcol<-function(table,label)paste0(table,"[",fpq_roi_excel_column(label),"]")
 current_table<-NULL;this<-function(label)paste0(current_table,"[[#This Row],[",fpq_roi_excel_column(label),"]]")
 lookup<-function(table,label)paste0("INDEX(",refcol(table,label),",MATCH(",this("Feature ID"),",",refcol(table,"Feature ID"),",0))")
 sumfor<-function(table,label)paste0("SUMIF(",refcol(table,"Feature ID"),",",this("Feature ID"),",",refcol(table,label),")")
 put_formula<-function(sheet,row,col,formula,value){openxlsx::writeFormula(wb,sheet,formula,startRow=row,startCol=col);idx<-as.character(match(sheet,sheets));all<-cache[[idx]];all[[cell(col,row)]]<-if(length(value)&&is.finite(value))as.numeric(value)else"";cache[[idx]]<<-all}
 table_serial<-0L;tables<-list();maxcols<-setNames(rep(1L,length(sheets)),sheets)
 put_table<-function(sheet,d,row=1,filter=TRUE,table_name=NULL,col=1L){
  if(anyDuplicated(tolower(names(d)))||any(nchar(names(d))>255))stop("Excel Table headings must be unique and at most 255 characters")
  clean<-d;nonfinite<-list();for(k in names(d))if(is.numeric(d[[k]])){bad<-which(is.infinite(d[[k]]));if(length(bad)){nonfinite[[k]]<-bad;clean[[k]][bad]<-NA_real_}}
  table_serial<<-table_serial+1L;if(is.null(table_name))table_name<-paste0("Settings_",table_serial)
  openxlsx::writeDataTable(wb,sheet,clean,startRow=row,startCol=col,tableName=table_name,tableStyle="TableStyleMedium2",withFilter=TRUE,bandedRows=TRUE,headerStyle=header,keepNA=FALSE)
  # Parameter values are mixed text/numeric, so type known numeric measurements explicitly.
  if(identical(names(d),c("Parameter","Value"))){numeric_parameters<-c("Spatial resolution (\u00b5m)","Total acquired pixels","Number of clusters","Radius","Shrinkage","Mass tolerance (ppm)","Quantified features");for(j in which(d$Parameter%in%numeric_parameters)){v<-suppressWarnings(as.numeric(d$Value[j]));if(is.finite(v)){openxlsx::writeData(wb,sheet,v,startRow=row+j,startCol=col+1L,colNames=FALSE);openxlsx::addStyle(wb,sheet,if(grepl("pixels|features|clusters",d$Parameter[j],ignore.case=TRUE))integer else openxlsx::createStyle(numFmt="0.########"),rows=row+j,cols=col+1L,stack=TRUE)}}}
  for(k in names(nonfinite))for(j in nonfinite[[k]])openxlsx::writeData(wb,sheet,if(d[[k]][j]>0)"+Inf"else"-Inf",startRow=row+j,startCol=col-1L+match(k,names(d)),colNames=FALSE)
  openxlsx::setRowHeights(wb,sheet,rows=row,heights=max(44,13*ceiling(max(nchar(names(d)))/20)+8));if(nrow(d))openxlsx::setRowHeights(wb,sheet,rows=row+seq_len(nrow(d)),heights=14.5)
  cols<-col-1L+seq_len(ncol(d));maxcols[[sheet]]<<-max(maxcols[[sheet]],max(cols));tables[[table_name]]<<-list(sheet=sheet,header_row=row,rows=nrow(d),first_column=col,columns=names(d))
  for(j in seq_along(d)){
   label<-names(d)[j];style<-NULL
   if(grepl("^Experimental m/z$",label))style<-mzstyle
   else if(grepl("log\u2082FC|fold.change",label,ignore.case=TRUE))style<-number
   else if(grepl("intensity sum|mean .*pixel|intensity scale",label))style<-sci
   else if(grepl("pixels \\(n\\)|Assigned pixels|Other retained pixels",label))style<-integer
   else if(grepl("Feature ID$|MZmine feature ID$|Stable region ID$|Region definition ID$",label))style<-textstyle
   if(!is.null(style)&&nrow(d))openxlsx::addStyle(wb,sheet,style,rows=row+seq_len(nrow(d)),cols=cols[j],gridExpand=TRUE,stack=TRUE)
  }
  invisible(table_name)
 }
 features<-r$features;features$feature_id<-as.character(features$feature_id);features$original_feature_id<-as.character(features$original_feature_id);features$target_mz<-as.numeric(features$target_mz);n<-nrow(features)
 if(!n||anyNA(features$feature_id)||anyDuplicated(features$feature_id))stop("Unique feature identities are required")
 qr<-1L;cr<-1L;rr<-1L;variant_records<-list();formula_checks<-list();pixel_tables<-list();definition_tables<-list();visible_calc_cols<-0L;hidden_tables<-list()
 for(vid in names(r$definition_info)) {
  vi<-match(vid,names(r$definition_info));ct<-paste0("calculation_def",vi);qt<-paste0("regional_def",vi);rt<-paste0("correspondence_def",vi);ht<-paste0("overflow_def",vi);current_table<-qt
  def<-r$definition_info[[vid]];ints<-r$intensities[r$intensities$variant==vid,,drop=FALSE];effects<-r$effects[r$effects$variant==vid&r$effects$normalization==primary,,drop=FALSE]
  comps<-unique(effects[,c("comparison_id","numerator_region_id","reference_region_id","numerator_name","reference_name"),drop=FALSE])
  roster<-r$specimens[[vid]];if(!length(roster))stop("Missing specimen identities")
  ids<-vapply(roster,function(s)s$id,"");names_by_id<-setNames(vapply(roster,function(s)s$name,""),ids)
  if(nrow(comps)==1L&&length(ids)==2L)ids<-c(comps$reference_region_id,comps$numerator_region_id)
  effect_labels<-make.unique(paste(comps$numerator_name,"vs",comps$reference_name,"log\u2082FC"),sep=" comparison ")
  if(length(r$definition_info)>1L){for(sh in c("Regional Quantification","Calculation Data",if(!is.null(reference))"Correspondence")){row<-switch(sh,"Regional Quantification"=qr,"Calculation Data"=cr,rr);openxlsx::writeData(wb,sh,paste("Region definition:",def$label),startRow=row,colNames=FALSE);openxlsx::addStyle(wb,sh,section,rows=row,cols=1:7,gridExpand=TRUE)};qr<-qr+1L;cr<-cr+1L;rr<-rr+1L}
  calc<-data.frame("Feature ID"=features$feature_id,"Experimental m/z"=features$target_mz,"Original MZmine feature ID"=features$original_feature_id,check.names=FALSE);calc_cols<-list();backend_ints<-list();technical<-data.frame("Feature ID"=features$feature_id,check.names=FALSE);overflow_any<-rep(FALSE,n)
  for(id in ids) {
   name<-names_by_id[[id]];cols<-list();assigned<-ints[ints$region_id==id,,drop=FALSE];if(!nrow(assigned))stop("Missing regional calculation records")
   calc[[paste(name,"assigned pixels (n)")]]<-rep(assigned$regional_pixels[1],n)
   for(norm in c("RAW","TIC")) {
    d<-ints[ints$region_id==id&ints$normalization==norm,,drop=FALSE];j<-match(features$feature_id,d$feature_id)
    if(anyNA(j)||anyDuplicated(d$feature_id))stop("Missing or duplicate feature calculation identity")
    fields<-c(positive_pixels="positive pixels (n)",zero_pixels="zero-intensity pixels (n)",intensity_sum="intensity sum",arithmetic_mean="backend mean per pixel")
    for(k in names(fields)){label<-paste(name,norm,fields[[k]]);calc[[label]]<-d[[k]][j];cols[[paste(norm,k,sep="_")]]<-label}
    key<-paste(id,norm,sep="\034");backend_ints[[key]]<-d[j,,drop=FALSE]
    bad<-is.infinite(d$intensity_sum[j])&d$intensity_sum[j]>0
    if(any(bad)){overflow_any<-overflow_any|bad;for(k in c("intensity_scale","scaled_intensity_sum"))technical[[paste(name,norm,k)]]<-d[[k]][j]}
   }
   calc_cols[[id]]<-cols
  }
  for(k in seq_len(nrow(comps)))for(norm in c("RAW","TIC")){
   d<-r$effects[r$effects$variant==vid&r$effects$comparison_id==comps$comparison_id[k]&r$effects$normalization==norm,,drop=FALSE];j<-match(features$feature_id,d$feature_id)
   label<-sub(" log\u2082FC$",paste0(" ",norm," log\u2082FC"),effect_labels[k]);calc[[label]]<-d$log2FC[j]
  }
  visible_calc_cols<-max(visible_calc_cols,ncol(calc));put_table("Calculation Data",calc,cr,table_name=ct)
  if(any(overflow_any)){hidden_tables[[length(hidden_tables)+1L]]<-list(name=ht,data=technical[overflow_any,,drop=FALSE],row=cr)}
  q<-data.frame("Feature ID"=features$feature_id,"Experimental m/z"=features$target_mz,"Putative annotation"=features$annotation_name,"Adduct"=features$annotation_adduct,check.names=FALSE)
  for(id in ids)q[[paste(names_by_id[[id]],"mean",paste0(primary,"/pixel"))]]<-NA_real_
  for(label in effect_labels)q[[label]]<-NA_real_
  put_table("Regional Quantification",q,qr,table_name=qt);openxlsx::setRowHeights(wb,"Regional Quantification",rows=qr+seq_len(n),heights=14.5*pmax(1,ceiling(nchar(features$annotation_name %||% rep("",n))/36)));qrows<-qr+seq_len(n);means<-list();effects_by_comp<-list()
  for(i in seq_along(ids)) {
   id<-ids[i];cols<-calc_cols[[id]];sc<-cols[[paste0(primary,"_intensity_sum")]];pc<-cols[[paste0(primary,"_positive_pixels")]];zc<-cols[[paste0(primary,"_zero_pixels")]]
   den<-paste0("(",sumfor(ct,pc),"+",sumfor(ct,zc),")");sumlookup<-lookup(ct,sc);ordinary<-paste0(sumlookup,"/",den)
   b<-backend_ints[[paste(id,primary,sep="\034")]];nv<-b$positive_pixels+b$zero_pixels;v<-b$intensity_sum;values<-rep(NA_real_,n);good<-nv>0&is.finite(v);values[good]<-v[good]/nv[good];overflow<-nv>0&is.infinite(v)&v>0
   formula<-paste0('IFERROR(IF(COUNT(',sumlookup,')<>1,"",',ordinary,'),"")')
   if(any(overflow)){
    mx<-paste(names_by_id[[id]],primary,"intensity_scale");ss<-paste(names_by_id[[id]],primary,"scaled_intensity_sum")
    fallback<-paste0("(",lookup(ht,ss),"/",den,")*",lookup(ht,mx))
    formula<-paste0('IFERROR(IF(',sumlookup,'="+Inf",',fallback,',IF(COUNT(',sumlookup,')<>1,"",',ordinary,')),"")');values[overflow]<-(b$scaled_intensity_sum[overflow]/nv[overflow])*b$intensity_scale[overflow]
   }
   if(!isTRUE(all.equal(values,b$arithmetic_mean,tolerance=1e-12,check.attributes=FALSE)))stop("Formula/backend mean mismatch")
   for(j in seq_len(n))put_formula("Regional Quantification",qrows[j],4L+i,formula,values[j]);means[[id]]<-values
  }
  for(k in seq_len(nrow(comps))) {
   nc<-4L+match(comps$numerator_region_id[k],ids);dc<-4L+match(comps$reference_region_id[k],ids);outcol<-4L+length(ids)+k
   nv<-means[[comps$numerator_region_id[k]]];dv<-means[[comps$reference_region_id[k]]];fc<-rep(NA_real_,n);ok<-is.finite(nv)&is.finite(dv)&nv>0&dv>0;fc[ok]<-log2(nv[ok])-log2(dv[ok]);effects_by_comp[[comps$comparison_id[k]]]<-list(column=outcol,label=effect_labels[k],values=fc)
   a<-this(names(q)[nc]);b<-this(names(q)[dc]);formula<-sprintf('IF(OR(COUNT(%s,%s)<>2,%s<=0,%s<=0),"",LOG(%s,2)-LOG(%s,2))',a,b,a,b,a,b)
   for(j in seq_len(n))put_formula("Regional Quantification",qrows[j],outcol,formula,fc[j])
   backend<-effects$log2FC[match(paste(comps$comparison_id[k],features$feature_id),paste(effects$comparison_id,effects$feature_id))];error<-if(any(ok))max(abs(fc[ok]-backend[ok]))else 0
   if(any(ok&!is.finite(backend))||error>1e-10)stop("Formula/backend fold-change mismatch")
   formula_checks[[length(formula_checks)+1L]]<-list(definition=vid,comparison=comps$comparison_id[k],finite=sum(ok),max_absolute_difference=error)
  }
  if(!is.null(reference)) {
   current_table<-rt;comp<-reference$comparison_id;if(!comp%in%names(effects_by_comp))stop("The independent reference comparison is absent from this definition")
   d<-reference$data;matched<-match(features$feature_id,d$feature_id);hit<-!is.na(matched)
   if(any(abs(features$target_mz[hit]-d$target_mz[matched[hit]])>1e-9))stop("Independent target m/z identity mismatch")
   ind<-d$log2FC[matched];sp<-effects_by_comp[[comp]];cx<-data.frame(features$feature_id,features$target_mz,features$annotation_name,ind,NA_real_,NA_real_,check.names=FALSE);names(cx)<-c("Feature ID","Experimental m/z","Putative annotation","Full-pixel quantitative log\u2082FC","Spatial regional log\u2082FC","Agreement")
   if("jackknife_stability"%in%names(d))cx[["Jackknife stability"]]<-d$jackknife_stability[matched]
   put_table("Correspondence",cx,rr,table_name=rt);openxlsx::setRowHeights(wb,"Correspondence",rows=rr+seq_len(n),heights=14.5*pmax(1,ceiling(nchar(features$annotation_name)/36)))
   a<-this("Full-pixel quantitative log\u2082FC");b<-this("Spatial regional log\u2082FC");af<-sprintf('IF(OR(COUNT(%s,%s)<>2,%s=0,%s=0),"",IF(SIGN(%s)=SIGN(%s),1,0))',a,b,a,b,a,b)
   for(j in seq_len(n)){row<-rr+j;put_formula("Correspondence",row,5,paste0('IFERROR(',lookup(qt,sp$label),',"")'),sp$values[j]);agreement<-if(is.finite(ind[j])&&is.finite(sp$values[j])&&ind[j]!=0&&sp$values[j]!=0)as.numeric(sign(ind[j])==sign(sp$values[j]))else NA_real_;put_formula("Correspondence",row,6,af,agreement)}
   openxlsx::addStyle(wb,"Correspondence",openxlsx::createStyle(numFmt="0",halign="right"),rows=rr+seq_len(n),cols=6,gridExpand=TRUE,stack=TRUE);rr<-rr+n+3L
  }
  pixels<-fpq_roi_read_table(def$csv);labelled<-fpq_roi_label_pixels(pixels,def$config)
  pixel_tables[[vid]]<-data.frame("Original spectrum ID"=pixels$spectrum_id,X=pixels$x,Y=pixels$y,Z=pixels$z,"Original SSC cluster"=pixels$cluster,"Assigned region"=labelled$specimen_name,"Acquisition identifier"=pixels$acquisition_id,"Original spectrum ordinal (zero-based)"=pixels$spectrum_index_0based,"Stable region ID"=labelled$region_id,"Assignment status"=pixels$assignment_status,"Region definition"=def$label,"SSC model ID"=pixels$ssc_model_id,"Component ID"=pixels$component_id,"Region definition ID"=vid,check.names=FALSE)
  variant_records[[vid]]<-list(definition=def$label,membership_sha256=def$hash,archived_approval=def$archived_approval,counts=def$counts,config=def$config)
  definition_tables[[vid]]<-data.frame("Region definition ID"=vid,Definition=def$label,"Calculation Table"=ct,"Regional Table"=qt,"Correspondence Table"=if(is.null(reference))"Not supplied"else rt,"Assigned pixels"=sum(unlist(def$counts)),check.names=FALSE)
  qr<-qr+n+3L;cr<-cr+n+3L
 }
 px<-do.call(rbind,pixel_tables);if(nrow(px)>1048575L)stop("Pixel Assignments exceeds the Excel Table row limit");put_table("Pixel Assignments",px,table_name="Pixel_Assignments")
 if(length(hidden_tables))for(t in hidden_tables)put_table("Calculation Data",t$data,t$row,table_name=t$name,col=visible_calc_cols+1L)
 # Exactly five sections. Structured anchor/boundary tables accompany complete portable records.
 sr<-1L
 section_write<-function(title,d){openxlsx::writeData(wb,"Analysis Settings",title,startRow=sr,colNames=FALSE);openxlsx::addStyle(wb,"Analysis Settings",section,rows=sr,cols=1:max(2,ncol(d)),gridExpand=TRUE);put_table("Analysis Settings",d,sr+1L);sr<<-sr+nrow(d)+4L}
 prop<-function(x)if(is.null(x))"Not recorded"else as.character(x)
 a<-fpq_roi_read_table(r$definition_info[[1]]$csv);context<-r$manifest$job$input_context %||% list();prov<-utils::modifyList(jsonlite::read_json(paste0(r$definition_info[[1]]$csv,".roi.json"))$provenance %||% list(),context$provenance %||% list())
 section_write("1. Acquisition information",data.frame(Parameter=c("Acquisition identifier","Ionization mode","Spatial resolution (\u00b5m)","Acquisition dimensions (X \u00d7 Y)","Total acquired pixels"),Value=c(r$manifest$job$regional$acquisition_id,r$manifest$job$regional$ion_mode,prop(prov$pixel_step_x_um),paste(diff(range(a$x))+1,diff(range(a$y))+1,sep=" \u00d7 "),nrow(a))))
 ssc<-prov$ssc_parameters %||% list();section_write("2. SSC segmentation",data.frame(Parameter=c("Method","Number of clusters","Radius","Shrinkage","Spatial weights","Selected clusters by definition"),Value=c(ssc$method %||% "SSC assignment model",length(unique(a$cluster)),prop(ssc$r),prop(ssc$s),prop(ssc$weights),paste(vapply(r$definition_info,function(v)paste0(v$label, ": ", paste(v$config$acquisitions[[r$manifest$job$regional$acquisition_id]]$selected_clusters,collapse=", ")),""),collapse="; "))))
 region_rows<-list();anchor_rows<-list();boundary_rows<-list();domain_rows<-list()
 for(v in r$definition_info){c<-v$config$acquisitions[[r$manifest$job$regional$acquisition_id]];region_rows[[length(region_rows)+1L]]<-data.frame(Definition=v$label,Method="SSC-guided anchor-based connected-component delineation",Connectivity="Four-neighbour","Recorded execution approval"=v$archived_approval,"Scientific acceptance"="Not assigned by export","Assigned pixels"=sum(unlist(v$counts)),"Other retained pixels"=nrow(a)-sum(unlist(v$counts)),"Minimum overlap"=c$minimum_overlap %||% NA,"Hole filling"="None","Spatial smoothing"="None",check.names=FALSE);for(anchor in c$anchors %||% list()){anchor$region<-fpq_roi_display(anchor$region,c);anchor_rows[[length(anchor_rows)+1L]]<-data.frame(Definition=v$label,Region=anchor$region,Xmin=anchor$x_min,Xmax=anchor$x_max,Ymin=anchor$y_min,Ymax=anchor$y_max,Zmin=anchor$z_min %||% 1,Zmax=anchor$z_max %||% 1,"Minimum overlap"=anchor$minimum_overlap %||% c$minimum_overlap,"X extent (coordinate units)"=anchor$x_max-anchor$x_min,"Y extent (coordinate units)"=anchor$y_max-anchor$y_min,check.names=FALSE)};for(bound in c$boundaries %||% list())boundary_rows[[length(boundary_rows)+1L]]<-data.frame(Definition=v$label,Axis=bound$axis,Coordinate=bound$value,"Exclusion half-width"=bound$band %||% 0,check.names=FALSE)}
 for(v in r$definition_info){c<-v$config$acquisitions[[r$manifest$job$regional$acquisition_id]];for(region in names(c$domains)){d<-c$domains[[region]];domain_rows[[length(domain_rows)+1L]]<-data.frame(Definition=v$label,Region=fpq_roi_display(region,c),Xmin=d$x_min %||% NA_real_,Xmax=d$x_max %||% NA_real_,Ymin=d$y_min %||% NA_real_,Ymax=d$y_max %||% NA_real_,Zmin=d$z_min %||% NA_real_,Zmax=d$z_max %||% NA_real_)}}
 section_write("3. Region delineation",do.call(rbind,region_rows));put_table("Analysis Settings",do.call(rbind,definition_tables),sr);sr<-sr+length(definition_tables)+3L
 for(entry in list(Anchors=anchor_rows,Boundaries=boundary_rows,Domains=domain_rows))if(length(entry)){put_table("Analysis Settings",do.call(rbind,entry),sr);sr<-sr+nrow(do.call(rbind,entry))+3L}
 section_write("4. Quantification settings",data.frame(Parameter=c("Feature selection","Quantified features","Extraction","Mass tolerance (ppm)","Primary normalization","Saved intensity representations","Regional aggregation","Zero intensities","Fold-change transformation","Empty or invalid regions","Zero denominator / numerator","Correspondence agreement"),Value=c(r$manifest$job$extraction$feature_selection,n,"Sum of original stored centroids within target window",r$manifest$job$extraction$tolerance_ppm,primary,"RAW and individually full-spectrum-TIC-normalized intensities","Sum of valid pixel intensities / valid pixel count","Valid zeros retained","log\u2082(numerator mean) \u2212 log\u2082(reference mean)","Mean and plotting effect blank; counts and backend estimability retained","+Inf / -Inf shown distinctly in Calculation Data; undefined and full estimability/validity statuses retained in original computational records; non-estimable plotting effects blank","1 same nonzero direction; 0 opposite direction; blank for zero, unmatched or non-estimable")))
 records<-list(Workbook_export_implementation=list(export_date=fpq_now(),software=fpq_roi_software_provenance(repository_root),source_sha256=setNames(lapply(c("R/spatial_roi_workbook.R","tools/spatial_roi_workbook_cache.py","R/spatial_roi_reference.R"),function(f)tolower(fpq_hash_file(file.path(repository_root,f)))),c("R/spatial_roi_workbook.R","tools/spatial_roi_workbook_cache.py","R/spatial_roi_reference.R"))),Run_manifest=r$manifest,Supplemental_actual_sum_provenance=r$sum_provenance,Definitions=variant_records,Identity_Table_Map=definition_tables,Excel_Tables=tables,Independent_reference=if(is.null(reference))NULL else reference[setdiff(names(reference),"data")],Formula_checks=formula_checks)
 json<-as.character(jsonlite::toJSON(fpq_roi_portable(records),auto_unbox=TRUE,pretty=TRUE,digits=NA,null="null"));starts<-seq(1,nchar(json),10000);settings<-data.frame(Record=seq_along(starts),"Portable execution and source records"=vapply(starts,function(pos)substr(json,pos,pos+9999),""),check.names=FALSE)
 section_write("5. Reproducibility and provenance",data.frame(Parameter=c("Software base version","Analysis completion (UTC)","Export date (UTC)","Formula cache policy","Compatible replay inputs"),Value=c(fpq_roi_software_provenance(repository_root)$base_application_version,if(is.null(r$manifest$completed_unix))"Not recorded"else format(as.POSIXct(r$manifest$completed_unix,origin="1970-01-01",tz="UTC"),"%Y-%m-%d %H:%M:%S UTC"),fpq_now(),"Calculated from unrounded source sums; automatic Excel recalculation on opening",paste0(tools::file_path_sans_ext(basename(path)),"_Replay_Inputs"))))
 put_table("Analysis Settings",settings,sr);sr<-sr+nrow(settings)+3L
 # Retain exact compatible replay artifacts automatically, using portable path metadata.
 replay_dir<-file.path(dirname(path),paste0(tools::file_path_sans_ext(basename(path)),"_Replay_Inputs"));if(dir.exists(replay_dir))stop("Replay export folder already exists")
 dir.create(replay_dir);for(i in seq_along(r$definition_info)){v<-r$definition_info[[i]];dest<-file.path(replay_dir,paste0("Regions_",i,".csv"));file.copy(v$csv,dest);meta<-jsonlite::read_json(paste0(v$csv,".roi.json"));jsonlite::write_json(fpq_roi_portable(meta),paste0(dest,".roi.json"),auto_unbox=TRUE,pretty=TRUE,digits=NA)}
 for(sh in sheets){openxlsx::freezePane(wb,sh,firstActiveRow=if(length(r$definition_info)>1L&&sh%in%c("Regional Quantification","Calculation Data","Correspondence"))3 else 2,firstActiveCol=3);openxlsx::setColWidths(wb,sh,cols=1:2,widths=c(24,18));if(maxcols[[sh]]>=3L)openxlsx::setColWidths(wb,sh,cols=3:maxcols[[sh]],widths=24);openxlsx::pageSetup(wb,sh,orientation="landscape",fitToWidth=1,fitToHeight=0)}
 openxlsx::setColWidths(wb,"Regional Quantification",cols=3,widths=45);openxlsx::setColWidths(wb,"Analysis Settings",cols=1,widths=44);openxlsx::setColWidths(wb,"Analysis Settings",cols=2,widths=100)
 if(!is.null(reference))openxlsx::setColWidths(wb,"Correspondence",cols=3,widths=45)
 for(sh in c("Regional Quantification",if(!is.null(reference))"Correspondence"))openxlsx::addStyle(wb,sh,openxlsx::createStyle(wrapText=TRUE,valign="center"),rows=2:if(sh=="Correspondence")rr else qr,cols=3,gridExpand=TRUE,stack=TRUE)
 if(length(hidden_tables))openxlsx::setColWidths(wb,"Calculation Data",cols=(visible_calc_cols+1L):maxcols[["Calculation Data"]],widths=24,hidden=TRUE)
 openxlsx::saveWorkbook(wb,path,overwrite=FALSE)
 cache_file<-tempfile(fileext=".json");jsonlite::write_json(cache,cache_file,auto_unbox=TRUE,digits=NA,null="null")
 processx::run(python,c(file.path(repository_root,"tools/spatial_roi_workbook_cache.py"),"--workbook",path,"--values",cache_file),error_on_status=TRUE)
 invisible(list(path=path,sheets=sheets,formula_checks=formula_checks,replay_directory=replay_dir,features=n,visible_calculation_columns=visible_calc_cols,tables=tables))
}
