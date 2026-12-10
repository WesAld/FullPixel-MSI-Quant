test_that("ROI coordinate identity is exact and complete", {
 m<-data.frame(acquisition_id="demo",spectrum_index_0based=0:3,spectrum_id=paste0("scan",1:4),x=c(1,2,4,5),y=1,z=1)
 s<-data.frame(x=c(5,1,4,2),y=1,cluster=c("a","a","a","a"))
 p<-fpq_roi_join_ssc(m,s)
 expect_equal(p$x,m$x);expect_error(fpq_roi_join_ssc(m,s[-1,]),"exactly cover")
 expect_error(fpq_roi_join_ssc(m,rbind(s,s[1,])),"exactly cover")
 bad<-m;bad$x[2]<-1;expect_error(fpq_roi_validate_map(bad),"Duplicate")
 s$x[1]<-5.5;expect_error(fpq_roi_join_ssc(m,s),"Invalid SSC")
 expect_equal(fpq_roi_components(p,rep(TRUE,4)),c(1L,1L,2L,2L))
})

test_that("ROI components respect planes, acquisition identity and diagonal gaps", {
 p<-data.frame(acquisition_id=c("a","a","b","a"),spectrum_index_0based=0:3,spectrum_id=letters[1:4],x=c(1,2,1,1),y=c(1,2,1,1),z=c(1,1,1,2),cluster="c")
 expect_equal(length(unique(fpq_roi_components(p,rep(TRUE,4)))),4L)
})

test_that("Shared chemical domains need explicit separation", {
 p<-data.frame(acquisition_id="a",spectrum_index_0based=0:4,spectrum_id=letters[1:5],x=1:5,y=1,z=1,cluster=c("a","b","a","b","a"),ssc_model_id="model")
 cfg<-list(connectivity=4,selected_clusters=c("a","b"),anchors=list(list(region="custom control",x_min=1,x_max=1,minimum_overlap=1),list(region="custom treatment",x_min=5,x_max=5,minimum_overlap=1)))
 res<-fpq_roi_assign(p,cfg);expect_true(all(res$assignment_status=="ambiguous"));expect_true(all(res$experimental_region==""))
 cfg$boundaries<-list(list(axis="x",value=3,band=0));res<-fpq_roi_assign(p,cfg)
 expect_equal(res$experimental_region,c("custom control","custom control","","custom treatment","custom treatment"))
 cfg$minimum_overlap<-10;cfg$anchors[[1]]$minimum_overlap<-10;cfg$anchors[[2]]$minimum_overlap<-10
 expect_false(any(fpq_roi_assign(p,cfg)$assignment_status=="assigned"))
})

test_that("Assignment XLSX and CSV replay are canonical and reject edits", {
 p<-data.frame(acquisition_id="a",spectrum_index_0based=0:2,spectrum_id=letters[1:3],x=1:3,y=1,z=1,cluster="c",ssc_model_id="m")
 cfg<-list(connectivity=4,selected_clusters="c",anchors=list(list(region="sample",x_min=1,x_max=1,minimum_overlap=1)))
 assigned<-fpq_roi_assign(p,cfg);rownames(assigned)<-paste0("arbitrary",1:3)
 for(ext in c("xlsx","csv")){
  path<-tempfile(fileext=paste0(".",ext));fpq_roi_export(path,assigned,cfg,approved=TRUE)
  exact<-fpq_roi_replay(path,p[3:1,],FALSE);recomputed<-fpq_roi_replay(path,p,TRUE)
  expect_identical(fpq_roi_hash(exact$pixels),fpq_roi_hash(recomputed$pixels));expect_true(exact$approved)
  bad<-p;bad$spectrum_id[1]<-"different";expect_error(fpq_roi_replay(path,bad),"map checksum")
 }
 changed<-assigned;changed$experimental_region[1]<-"forged";expect_false(fpq_roi_hash(changed)==fpq_roi_hash(assigned))
})

test_that("ROI rejects invalid settings and handles explicitly seeded fragments", {
 p<-data.frame(acquisition_id="a",spectrum_index_0based=0:3,spectrum_id=letters[1:4],x=c(1,2,5,6),y=1,z=1,cluster="c",ssc_model_id="m")
 cfg<-list(connectivity=4,selected_clusters="c",anchors=list(list(region="same specimen",x_min=1,x_max=1,minimum_overlap=1)))
 expect_equal(sum(fpq_roi_assign(p,cfg)$assignment_status=="assigned"),2L)
 cfg$anchors[[2]]<-list(region="same specimen",x_min=5,x_max=5,minimum_overlap=1)
 expect_true(all(fpq_roi_assign(p,cfg)$assignment_status=="assigned"))
 cfg$connectivity<-4.5;expect_error(fpq_roi_assign(p,cfg),"four-neighbour")
 cfg$connectivity<-4;cfg$anchors[[1]]$minimum_overlap<-1.5;expect_error(fpq_roi_assign(p,cfg),"positive integer")
 cfg$anchors[[1]]$minimum_overlap<-1;cfg$anchors[[1]]$x_min<-NA_real_;expect_error(fpq_roi_assign(p,cfg),"finite scalar")
})
