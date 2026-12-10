test_that("native reference import uses stored full-data effects and original jackknife flags",{
 f<-tempfile(fileext='.xlsx');w<-openxlsx::createWorkbook();openxlsx::addWorksheet(w,'All_Features_TIC_Normalized');openxlsx::writeData(w,1,data.frame(ion_mode=c('ION','OTHER'),target_id=c('MZ_000001','MZ_000001'),target_mz=c(123.4,234.5),log2FC_Exposed_vs_Basal=c(-1,2)));openxlsx::addWorksheet(w,'Mean_Log2FC');openxlsx::writeData(w,2,data.frame(MeanLog2FC=999));openxlsx::addWorksheet(w,'Jackknife_Log2FC');openxlsx::writeData(w,3,data.frame(ion_mode=c('ION','OTHER'),target_id=c('MZ_000001','MZ_000001'),target_mz=c(123.4,234.5),JK_Omit_R1_Log2FC=c(777,777),Direction_Stable=c(TRUE,FALSE),N_Jackknife_Valid=3,N_Jackknife_Requested=3));openxlsx::saveWorkbook(w,f)
 d<-fpq_roi_read_native_reference(f);expect_equal(d$data$log2FC,c(-1,2));expect_equal(d$data$jackknife_stability,c('Stable','Unstable'));expect_equal(d$effect_column,'log2FC_Exposed_vs_Basal');expect_equal(d$normalization,'TIC');expect_equal(d$numerator,'Exposed');expect_equal(d$reference,'Basal');expect_equal(d$data$feature_id,c('ION|MZ_000001','OTHER|MZ_000001'))
})
test_that("portable source paths never rewrite specimen names or null configuration fields",{
 x<-list(path=file.path(tempdir(),'input.csv'),specimen_name='/Dose A',optional=NULL,anchors=list(list(region='/a valid specimen label')))
 p<-fpq_roi_portable(x);expect_equal(p$path,'input.csv');expect_equal(p$specimen_name,x$specimen_name);expect_named(p,names(x));expect_null(p$optional);expect_equal(p$anchors,x$anchors)
})
test_that("an armed specimen is authoritative while the dropdown update is still in flight",{
 p<-data.frame(acquisition_id='A',spectrum_index_0based=0:3,spectrum_id=letters[1:4],x=c(1,2,4,5),y=1,z=1,cluster='1',ssc_model_id='model');c<-fpq_roi_registry(list(acquisitions=list(A=list(connectivity=4L,selected_clusters='1',specimen_names=c('First','Second'),anchors=list(),minimum_overlap=1L))))
 shiny::testServer(fpq_spatial_roi_server,args=list(repository_root=fpq_repo_root()),{
  session$setInputs(acquisition='A',specimen='First',tool='anchor',anchor_pixels=1,minimum=1,pitch=0);pixels(p);cfg(c);anchor_mode('Second');anchor(4,1,1,region=anchor_mode());expect_equal(tail(getcfg()$anchors,1)[[1]]$region,'Second');expect_equal(sum(result()$experimental_region=='Second'),2)
  session$setInputs(approve=1);session$flushReact();expect_true(approved());expect_equal(integrity()$status,'approved')
  anchor(1,1,1,region='First');expect_false(approved());expect_equal(integrity()$status,'validated')
 })
})

test_that("export denominators reconcile positive, zero and invalid pixels exactly",{
 d<-data.frame(positive_pixels=c(2,0),zero_pixels=c(3,0),valid_pixels=c(5,0),invalid_pixels=c(1,6),regional_pixels=c(6,6))
 expect_true(fpq_roi_export_count_check(d));bad<-d;bad$valid_pixels[1]<-4;expect_error(fpq_roi_export_count_check(bad),"Positive plus zero")
 bad<-d;bad$invalid_pixels[1]<-0;expect_error(fpq_roi_export_count_check(bad),"Valid plus invalid")
 bad<-d;bad$zero_pixels[1]<-NA;expect_error(fpq_roi_export_count_check(bad),"Invalid export pixel counts")
})
test_that("structured headers preserve ordinary labels and escape Excel special characters",{
 expect_identical(fpq_roi_excel_column("CTRL TIC intensity sum"),"CTRL TIC intensity sum")
 expect_identical(fpq_roi_excel_column("Dose [A] #1"),"Dose '[A'] '#1")
})

test_that("Excel export rejects unsupported subnormals rather than silently displaying zero",{
 expect_true(fpq_roi_excel_numeric_check(list(c(0,NA,Inf,-Inf,1e-300,1e308))))
 expect_error(fpq_roi_excel_numeric_check(list(c(1e-310))),"Excel cannot represent finite subnormal")
})
