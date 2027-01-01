# One file with everything adding_rungs.qmd reads.
a<-read.csv("raw_results/full_all.csv");b<-read.csv("raw_results/full_bin.csv");r2<-readRDS("raw_results/round2.rds")
no<-function(t)!t%in%readLines("code/withdrawn_tables.txt");a<-a[no(a$table),];b<-b[no(b$table),];r2$res<-r2$res[no(r2$res$table),];r2$ids<-r2$ids[no(r2$ids$table),]   # tables withdrawn from IRW since the run
keep<-c("table","part","model","K","N","J","gain","se","t.gain","t.se","omega_c","omega_t","b2.omega_c","b2.omega_t","acc","BIC","conv","memext","likert","src")
q<-r2$res;sim<-q[q$part=="sim",c("table","model","gain","se","omega_c","omega_t")];q<-q[q$part!="sim",];q$conv<-as.logical(q$conv);q[setdiff(keep,names(q))]<-NA   # parts mix_s2 ... alt_s3 (extra holdouts) and id_s1 (identification checks)
saveRDS(list(full=rbind(a[keep],q[keep]),bin=b[c("table","bin_pool","bin_item")],cross=read.csv("results/merge_cross.csv"),merge=read.csv("results/merge2_all.csv"),subs=read.csv("results/subscale_all.csv"),sim=sim,ids=r2$ids,pmet=read.csv("results/pmet_ours.csv"),cor=read.csv("results/corboth.csv")),"vignette/adding_rungs_data/adding_rungs_results.rds",compress="xz")
