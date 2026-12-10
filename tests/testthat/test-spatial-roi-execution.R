test_that("independent correspondence uses exact identity and direction", {
 spatial<-data.frame(feature_id=c("NEG|MZ_000001","NEG|MZ_000002","NEG|MZ_000003"),target_mz=c(100,200,300),log2FC=c(-1,2,Inf))
 other<-data.frame(id=c("NEG|MZ_000001","NEG|MZ_000002","NEG|MZ_000003"),mz=c(100,200,300),fc=c(-2,-3,1))
 expect_error(fpq_roi_correspondence(spatial,other,"id","mz","fc"),"Confirm")
 d<-fpq_roi_correspondence(spatial,other,"id","mz","fc",TRUE)
 expect_equal(d$directional_correspondence,c("Same direction","Different direction","Non-estimable comparison"))
 expect_equal(d$log2FC_difference[1:2],c(1,5))
 other$mz[1]<-100.0001
 expect_error(fpq_roi_correspondence(spatial,other,"id","mz","fc",TRUE),"different registered target mass")
 other$mz[1]<-100;other$id[2]<-other$id[1]
 expect_error(fpq_roi_correspondence(spatial,other,"id","mz","fc",TRUE),"unique")
 other<-other[FALSE,]
 d<-fpq_roi_correspondence(spatial,other,"id","mz","fc",TRUE)
 expect_true(all(d$directional_correspondence=="No exact feature-ID match"))
 other<-data.frame(id="NEG|MZ_000001",mz=100,fc="wrong column")
 expect_error(fpq_roi_correspondence(spatial,other,"id","mz","fc",TRUE),"numerical log2")
})

test_that("completed regional run loader refuses non-complete runs", {
 path<-tempfile();dir.create(path)
 jsonlite::write_json(list(regional=list(output_sha256=list())),file.path(path,"Run_Manifest.json"),auto_unbox=TRUE)
 jsonlite::write_json(list(status="cancelled"),file.path(path,"Progress.json"),auto_unbox=TRUE)
 expect_error(fpq_roi_read_results(path),"Only completed")
})

test_that("registered independent identities retain exact mode and original ID", {
 catalog<-data.frame(feature_id=c("NEG|MZ_000001","NEG|MZ_000002"),original_feature_id=c("007","9"))
 d<-data.frame(id=c("007","9","007"),mode=c("NEG","NEG","POS"))
 x<-fpq_roi_independent_identities(d,catalog,"NEG","id","original","mode")
 expect_equal(x$id,catalog$feature_id)
 d<-data.frame(id=c("MZ_000001","MZ_000002"))
 expect_equal(fpq_roi_independent_identities(d,catalog,"NEG","id","target")$id,catalog$feature_id)
 expect_error(fpq_roi_independent_identities(d,catalog,"NEG","id","nearest_mz"),"Unknown")
})

test_that("empty comparison regions are rejected before original-spectrum extraction", {
 cfg<-fpq_roi_registry(list(acquisitions=list(A=list(anchors=list(list(region="CTRL"),list(region="PVL"))))))
 ids<-setNames(vapply(cfg$acquisitions$A$specimens,function(s)s$id,""),c("CTRL","PVL"))
 p<-data.frame(acquisition_id="A",experimental_region="CTRL",assignment_status="assigned")
 comparison<-list(list(numerator_region_id=ids[["PVL"]],reference_region_id=ids[["CTRL"]]))
 expect_error(fpq_roi_check_comparisons(p,cfg,comparison),"assigned pixels")
 p<-rbind(p,data.frame(acquisition_id="A",experimental_region="PVL",assignment_status="assigned"))
 expect_silent(fpq_roi_check_comparisons(p,cfg,comparison))
})

test_that("reproducibility workbooks declare their complete used ranges", {
 w<-openxlsx::createWorkbook();openxlsx::addWorksheet(w,"Results");d<-data.frame(ID=c("001","002"),Intensity=c(0,2))
 openxlsx::writeData(w,1,d);fpq_roi_workbook_dimension(w,1,d)
 expect_identical(w$worksheets[[1]]$dimension,'<dimension ref="A1:B3"/>')
})
