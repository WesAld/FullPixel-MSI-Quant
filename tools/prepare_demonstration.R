args<-commandArgs(TRUE);root<-normalizePath(args[1],winslash='/');out<-normalizePath(args[2],winslash='/');python<-args[3];Sys.setenv(FULLPIXEL_MSI_QUANT_ROOT=root);pkgload::load_all(root,quiet=TRUE)
for(mode in c('POS','NEG')){
 d<-file.path(out,mode);mapfile<-file.path(d,'Acquisition_Map.csv')
 system2(python,c(shQuote(file.path(root,'tools/spatial_roi_acquisition_map.py')),'--imzml',shQuote(file.path(d,paste0(mode,'_Spatial.imzML'))),'--ibd',shQuote(file.path(d,paste0(mode,'_Spatial.ibd'))),'--acquisition-id',mode,'--output',shQuote(mapfile)))
 m<-fpq_roi_read_table(mapfile);s<-fpq_roi_read_table(file.path(d,'SSC_Coordinates.csv'));p<-fpq_roi_join_ssc(m,s)
 c<-list(connectivity=4L,selected_clusters=c('2','3'),anchors=list(list(region='Control',x_min=11,x_max=13,y_min=9,y_max=11,minimum_overlap=1),list(region='Exposed',x_min=11,x_max=13,y_min=30,y_max=32,minimum_overlap=1)),minimum_overlap=1L,specimen_names=c('Control','Exposed'))
 config<-fpq_roi_registry(list(acquisitions=setNames(list(c),mode)));a<-fpq_roi_assign(p,config);a<-fpq_roi_label_pixels(a,config)
 fpq_roi_export(file.path(d,'Approved_Assignment.csv'),a,config,provenance=list(kind='Synthetic demonstration; geometric labels, not learned SSC'),approved=TRUE)
 replay<-fpq_roi_replay(file.path(d,'Approved_Assignment.csv'),m,TRUE);stopifnot(identical(fpq_roi_hash(a),fpq_roi_hash(replay$pixels)))
 cat(mode,'assigned',sum(a$assignment_status=='assigned'),'unassigned',sum(a$assignment_status!='assigned'),'\n')
}
