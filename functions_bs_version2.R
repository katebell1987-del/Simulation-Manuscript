
library(gtools)

 bs_runinfo<-function(tpc,reps,file_directory){
   file_key<-rep(tpc,each=reps)
   filenames_output<-list.files(file_directory, pattern="output_bsrun[0-9]+\\.txt",full.names = TRUE)
   filenames_reorder<-mixedsort(filenames_output)
   if( length(file_key) != length(filenames_reorder) ) stop('Reps do not equal the number of output files')
   file_names_parameters<-cbind(file_key,filenames_reorder)
   file_names_parameters[,1]<-as.numeric(file_names_parameters[,1])
   colnames(file_names_parameters)<-c("tpc","File")
   return(as.data.frame(file_names_parameters))
 }
 
 tpc<-c(3)# list of tpc
 reps<-30 # list of reps
 file_info<-bs_runinfo(tpc=tpc,reps=reps,file_directory ="/Volumes/data_s1/Kate_ClimateModel/NetLogo-6.4.0-64/models/TPC3_update2_1_cc100/output_files/")
 
 file_directory<-"/Volumes/data_s1/Kate_ClimateModel/NetLogo-6.4.0-64/models/TPC3_update2_1_cc100/output_files/" # directory for output files to read in
 perTPC_perLifeStage<-function(tpc,lifestage,file_info){
   ldf<-lapply(file_info$File[file_info$tpc==tpc], function(x){read.csv(x,header=F,sep=" ")}) # there are 60 runs total, ten per beta value
   time<-read.csv("/Volumes/data_s1/Kate_ClimateModel/NetLogo-6.4.0-64/models/TPC3_update2_1_cc100/output_files/output_bsrun1.txt",header=F,sep=" ")
   time_info<-time[-c(1),c(3:4)]
   colnames(time_info)<-c("Day","Year")
   life_stage_key<-as.data.frame(matrix(NA,nrow=4,ncol=5))
   colnames(life_stage_key)<-c("lifestage","start_good","end_good","start_ok","end_ok")
   life_stage_key[,1]<-c("eggs","larvae","pupae","adults")
   life_stage_key[1,2:5]<-c(32,77,216,475)
   life_stage_key[2,2:5]<-c(78,123,476,735)
   life_stage_key[3,2:5]<-c(124,169,736,995)
   life_stage_key[4,2:5]<-c(170,215,996,1255)
   keep_ind_good<-lapply(ldf,function(x){x[-c(1),c(life_stage_key$start_good[life_stage_key$lifestage==lifestage]):(life_stage_key$end_good[life_stage_key$lifestage==lifestage])]})
   keep_ind_ok<-lapply(ldf,function(x){x[-c(1),c(life_stage_key$start_ok[life_stage_key$lifestage==lifestage]):(life_stage_key$end_ok[life_stage_key$lifestage==lifestage])]})
   rm(ldf) # remove files because they're bulky
   column_odd<- seq_len(ncol(keep_ind_good[[1]])) %% 2 # Make vector of 0's and 1's to use to split the data frame
   patch.IDs_good<-lapply(keep_ind_good,function(x){x[,column_odd==0]}) # Split patches and counts into separate vectors
   patch.counts_good<-lapply(keep_ind_good,function(x){x[,column_odd==1]})
   rm(keep_ind_good,column_odd)
   column_odd<- seq_len(ncol(keep_ind_ok[[1]])) %% 2 # Make vector of 0's and 1's to use to split the data frame
   patch.IDs_ok<-lapply(keep_ind_ok,function(x){x[,column_odd==0]}) # Split patches and counts into separate vectors
   patch.counts_ok<-lapply(keep_ind_ok,function(x){x[,column_odd==1]})
   rm(keep_ind_ok,column_odd)
   # order returns the column number for the sorted row i.e. if patch 73 is the 21st column, it will return 21 as the first number
   temp_good<-lapply(patch.IDs_good,function(x){t(apply(x, 1, order))})
   list_patches_good<-mapply(function(y,z){t(sapply(seq(nrow(y)), function(x) y[x,z[x,]]))},y=patch.counts_good,z=temp_good,SIMPLIFY=FALSE)
   rm(patch.IDs_good,patch.counts_good,temp_good)
   fix_patches_good<-lapply(list_patches_good,as.data.frame) #need to add time here
   fix_patches_good<-lapply(fix_patches_good,function(x){
     check<-length(x[,1])
     if (check< 18628){cbind(time_info[1:check,],x)}
     else(cbind(time_info,x))})
   fix_patches_good<-lapply(fix_patches_good,function(x){sapply(x,as.numeric)})
   save(fix_patches_good,file=paste(file_directory,"Results/",lifestage,"_good_",tpc,".Rda",sep=""))
   temp_ok<-lapply(patch.IDs_ok,function(x){t(apply(x, 1, order))})
   list_patches_ok<-mapply(function(y,z){t(sapply(seq(nrow(y)), function(x) y[x,z[x,]]))},y=patch.counts_ok,z=temp_ok,SIMPLIFY=FALSE)
   rm(patch.IDs_ok,patch.counts_ok,temp_ok)
   fix_patches_ok<-lapply(list_patches_ok,as.data.frame) #need to add time here
   fix_patches_ok<-lapply(fix_patches_ok,function(x){
     check<-length(x[,1])
     if (check< 18628){cbind(time_info[1:check,],x)}
     else(cbind(time_info,x))})
   fix_patches_ok<-lapply(fix_patches_ok,function(x){sapply(x,as.numeric)})
   save(fix_patches_ok,file=paste(file_directory,"Results/",lifestage,"_ok_",tpc,".Rda",sep=""))
 }
 
 #"eggs","larvae",,"adults"
 lifestages<-c("eggs","larvae","pupae","adults")
 for (j in 1:1){ ## betas
   for (i in 1:4){ ## lifestages
     lifestage<-lifestages[i]
     tpc<-tpc[j]
     perTPC_perLifeStage(tpc=tpc,lifestage = lifestage,file_info = file_info)
   }
 }
