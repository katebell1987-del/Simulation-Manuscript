library(dplyr)
#library(lme4)
library(gtools)
setwd("/Volumes/data_s1/Kate_ClimateModel/Model_output/")


# Read in data
load("/Volumes/data_s1/Kate_ClimateModel/weather_patches.RData")
tpc_directory<-"TPC4_update2_1"
tpc_number<-4
load(paste("/Volumes/data_s1/Kate_ClimateModel/NetLogo-6.4.0-64/models/",tpc_directory,"/output_files/Results/adults_good_",tpc_number,".Rda",sep=""))
reps<-30

# Define the six different time sets
time_sets <- list(
  set1 = c(seq(11, 20, by = 1), seq(31, 50)),
  set2 = c(seq(11, 30, by = 1), seq(41, 50)),
  set3 = c(seq(11, 25, by = 1), seq(31, 35, by = 1), seq(41, 50, by = 1)),
  set4 = c(seq(41, 50, by = 1)),
  set5 = c(seq(31, 50, by = 1)),
  set6 = c(seq(21, 50, by = 1))
)

# Loop over each time set
for (time_set_name in names(time_sets)) {
  
 # Get the current time set
 current_set <- time_sets[[time_set_name]]


time_fix<-time_info[time_info$Year%in%current_set,]
weather<-read.csv(paste0("/Volumes/data_s1/Kate_ClimateModel/NetLogo-6.4.0-64/models/",tpc_directory,"/tmaxdeg_version2.csv"),header=F)
weather_time<-cbind(weather[1:length(time_fix[,1]),],time_fix)
weather_patches<-as.data.frame(matrix(NA,nrow=1,ncol=3))
colnames(weather_patches)<-c("Year","Average","Site")
for (i in 1:23){
  weather_justsummer<-weather_time[weather_time$Day>=150 & weather_time$Day<=300,c(which(order_all_patches==order_good_patches[i]),155)]
  summary_weather<-aggregate(weather_justsummer[,1],list(weather_justsummer[,2]),FUN=mean)
  summary_weather<-cbind(summary_weather,rep(order_good_patches[i],length(unique(time_fix$Year))))
  colnames(summary_weather)<-c("Year","Average","Site")
  weather_patches<-rbind(weather_patches,summary_weather)
}
weather_patches<-weather_patches[-c(1),]

# Daily counts

counts_allpatches<-as.data.frame(matrix(NA,nrow=1,ncol=4))
colnames(counts_allpatches)<-c("Day","Year","Count","Site")
total_counts_good<-rapply(fix_patches_good,function(x){
  x<-x[x[,2]>10,]
  years<-unique(x[,2])
  total_counts_1<-list()
  for (i in 1:(length(years)-1)){
    temp<-x[x[,2]==years[i],]
    total_counts_1[[i]]<-as.data.frame(temp[temp[,1]>175 & temp[,1] <360,])
  }
  total_counts<-do.call(rbind,total_counts_1)
  counts_allpatches<-list()
  for (i in 1:23){
    counts_allpatches[[i]]<-cbind(total_counts[,c(1:2,(i+2))],rep(order_good_patches[i],length(total_counts[,1])))
    colnames(counts_allpatches[[i]])<-c("Day","Year","Count","Site")
  }
  out<-do.call("rbind",counts_allpatches)
  return(out)
},how="list")

# Biweekly counts

counts_allpatches<-as.data.frame(matrix(NA,nrow=1,ncol=4))
colnames(counts_allpatches)<-c("Day","Year","Count","Site")
biweekly_counts_good<-rapply(fix_patches_good,function(x){
  x<-x[x[,2]>10,]
  years<-unique(x[,2])
  total_counts_1<-list()
  for (i in 1:(length(years)-1)){
    temp<-x[x[,2]==years[i],]
    total_counts_1[[i]]<-as.data.frame(temp[temp[,1]>175 & temp[,1] <360,])
  }
  total_counts<-do.call(rbind,total_counts_1)
  biweekly_counts<-total_counts %>%
    slice(which(row_number() %% 14 == 1)) ### does the day of the count need to be the same across years? Or will this work
  counts_allpatches<-list()
  for (i in 1:23){
    counts_allpatches[[i]]<-cbind(biweekly_counts[,c(1:2,(i+2))],rep(order_good_patches[i],length(biweekly_counts[,1])))
    colnames(counts_allpatches[[i]])<-c("Day","Year","Count","Site")
  }
  out<-do.call("rbind",counts_allpatches)
  return(out)
},how="list")

# Monthly counts

counts_allpatches<-as.data.frame(matrix(NA,nrow=1,ncol=4))
colnames(counts_allpatches)<-c("Day","Year","Count","Site")
monthly_counts_good<-rapply(fix_patches_good,function(x){
  x<-x[x[,2]>10,]
  years<-unique(x[,2])
  total_counts_1<-list()
  for (i in 1:(length(years)-1)){
    temp<-x[x[,2]==years[i],]
    total_counts_1[[i]]<-as.data.frame(temp[temp[,1]>175 & temp[,1] <360,])
  }
  total_counts<-do.call(rbind,total_counts_1)
  monthly_counts<-total_counts %>%
    slice(which(row_number() %% 28 == 1)) ### does the day of the count need to be the same across years? Or will this work
  counts_allpatches<-list()
  for (i in 1:23){
    counts_allpatches[[i]]<-cbind(monthly_counts[,c(1:2,(i+2))],rep(order_good_patches[i],length(monthly_counts[,1])))
    colnames(counts_allpatches[[i]])<-c("Day","Year","Count","Site")
  }
  out<-do.call("rbind",counts_allpatches)
  return(out)
},how="list")

# 1.Daily day positives

daily_dp<-lapply(total_counts_good,function(x){
  x<-x[x[,2]>10,]
  day_positives_keep<-as.data.frame(matrix(NA,nrow=40,ncol=4))
  colnames(day_positives_keep)<-c("Year","Site","DayPositives","DayNegatives")
  list_year<-unique(x[,2])
  for (i in 1:23){
    day_positives<-as.data.frame(matrix(NA,nrow=40,ncol=4))
    colnames(day_positives)<-c("Year","Site","DayPositives","DayNegatives")
    for (j in 1:length(list_year)){
      day_positives$Year[j]<-list_year[j]
      day_positives$Site[j]<-order_good_patches[i]
      temp<-as.data.frame(x[,3][x[,2]==list_year[j] & x[,4]==order_good_patches[i]]) 
      temp.1<-apply(temp,1,FUN=function(x){rbinom(1,x,prob=0.1)})
      day_positives$DayPositives[j]<-length(which(temp.1!=0))
      day_positives$DayNegatives[j]<-length(which(temp.1==0))
    }
    day_positives_keep<-rbind(day_positives_keep,day_positives)
  }
  day_positives_keep<-day_positives_keep[-c(1),]
  day_positives_keep<-na.omit(day_positives_keep)
  return(day_positives_keep)
})

data_analyze_daily_dp<-lapply(daily_dp,function(x){data_analyze_daily_dp<-merge(x,weather_patches,by=c("Year","Site"))
data_analyze_daily_dp$Site<-as.factor(data_analyze_daily_dp$Site)
data_analyze_daily_dp$Average<-scale(data_analyze_daily_dp$Average)
return(data_analyze_daily_dp)
})
out_daily_dp<-lapply(data_analyze_daily_dp,function(x){glm(cbind(DayPositives,DayNegatives) ~ Average + Year,data = x,family=binomial)})

# 2. Biweekly day positives

biweekly_dp<-lapply(biweekly_counts_good,function(x){
  biweekly_dp<-as.data.frame(matrix(NA,nrow=40,ncol=4))
  colnames(biweekly_dp)<-c("Year","Site","DayPositives","DayNegatives")
  list_year<-unique(x[,2])
  for (i in 1:23){
    day_positives<-as.data.frame(matrix(NA,nrow=40,ncol=4))
    colnames(day_positives)<-c("Year","Site","DayPositives","DayNegatives")
    for (j in 1:length(list_year)){
      day_positives$Year[j]<-list_year[j]
      day_positives$Site[j]<-order_good_patches[i]
      temp<-as.data.frame(x[,3][x[,2]==list_year[j] & x[,4]==order_good_patches[i]]) #Need this to happen for every day then add them? 
      temp.1<-apply(temp,1,FUN=function(x){rbinom(1,x,prob=0.1)})
      day_positives$DayPositives[j]<-length(which(temp.1!=0))
      day_positives$DayNegatives[j]<-length(which(temp.1==0))
    }
    biweekly_dp<-rbind(biweekly_dp,day_positives)
  }
  biweekly_dp<-biweekly_dp[-c(1),]
  biweekly_dp<-na.omit(biweekly_dp)
  return(biweekly_dp)
})

data_analyze_biweekly_dp<-lapply(biweekly_dp,function(x){data_analyze_biweekly_dp<-merge(x,weather_patches,by=c("Year","Site"))
data_analyze_biweekly_dp$Site<-as.factor(data_analyze_biweekly_dp$Site)
data_analyze_biweekly_dp$Average<-scale(data_analyze_biweekly_dp$Average)
return(data_analyze_biweekly_dp)
})

out_biweekly_dp<-lapply(data_analyze_biweekly_dp,function(x){glm(cbind(DayPositives,DayNegatives) ~ Average + Year,data = x,family=binomial)})

# 3. Monthly day positives

monthly_dp<-lapply(monthly_counts_good,function(x){
  monthly_dp<-as.data.frame(matrix(NA,nrow=40,ncol=4))
  colnames(monthly_dp)<-c("Year","Site","DayPositives","DayNegatives")
  list_year<-unique(x[,2])
  for (i in 1:23){
    day_positives<-as.data.frame(matrix(NA,nrow=40,ncol=4))
    colnames(day_positives)<-c("Year","Site","DayPositives","DayNegatives")
    for (j in 1:length(list_year)){
      day_positives$Year[j]<-list_year[j]
      day_positives$Site[j]<-order_good_patches[i]
      temp<-as.data.frame(x[,3][x[,2]==list_year[j] & x[,4]==order_good_patches[i]]) #Need this to happen for every day then add them? 
      temp.1<-apply(temp,1,FUN=function(x){rbinom(1,x,prob=0.1)})
      day_positives$DayPositives[j]<-length(which(temp.1!=0))
      day_positives$DayNegatives[j]<-length(which(temp.1==0))
    }
    monthly_dp<-rbind(monthly_dp,day_positives)
  }
  monthly_dp<-monthly_dp[-c(1),]
  monthly_dp<-na.omit(monthly_dp)
  return(monthly_dp)
})

data_analyze_monthly_dp<-lapply(monthly_dp,function(x){data_analyze_monthly_dp<-merge(x,weather_patches,by=c("Year","Site"))
data_analyze_monthly_dp$Site<-as.factor(data_analyze_monthly_dp$Site)
data_analyze_monthly_dp$Average<-scale(data_analyze_monthly_dp$Average)
return(data_analyze_monthly_dp)
})

out_monthly_dp<-lapply(data_analyze_monthly_dp,function(x){glm(cbind(DayPositives,DayNegatives) ~ Average + Year,data = x,family=binomial)})

# 4. Annual day positives

annual_dp<-rapply(fix_patches_good,function(x){
  x<-x[x[,2]>10,]
  present<-x[rowSums(x[,-c(1:2)])>0,]
  median1<-tapply(present[,1],present[,2],median)
  median1<-round(median1)
  years<-unique(x[,2])
  total_counts_1<-list()
  for (i in 1:(length(years)-1)){
    temp<-x[x[,2]==years[i],]
    total_counts_1[[i]]<-temp[temp[,1] == median1[i],]
  }
  total_counts<-do.call(rbind,total_counts_1)
  annual_dp_allpatches<-list()
  for (i in 1:23){
    temp<-as.data.frame(total_counts[,(i+2)]) #Need this to happen for every day then add them? 
    temp.1<-apply(temp,1,FUN=function(x){rbinom(1,x,prob=0.1)})
    temp.1<-as.data.frame(temp.1)
    daypos.temp<-apply(temp.1,1,FUN=function(x){if (x == 0){0} else {1}})
    daypos.temp<-as.data.frame(daypos.temp)
    dayneg.temp<-apply(daypos.temp,1,FUN=function(x){if (x == 0){1} else {0}})
    annual_dp_allpatches[[i]]<-cbind(total_counts[,c(2)],rep(order_good_patches[i],length(total_counts[,2])),daypos.temp,dayneg.temp)
    colnames(annual_dp_allpatches[[i]])<-c("Year","Site","DayPositives","DayNegatives")
  }
  out<-do.call("rbind",annual_dp_allpatches)
  return(out)
},how="list")

data_analyze_annual_dp<-lapply(annual_dp,function(x){data_analyze<-merge(x,weather_patches,by=c("Year","Site"))
data_analyze$Site<-as.factor(data_analyze$Site)
data_analyze$Average<-scale(data_analyze$Average)
return(data_analyze)
})

out_annual_dp<-lapply(data_analyze_annual_dp,function(x){glm(cbind(DayPositives,DayNegatives) ~ Average + Year,data = x,family=binomial)})

# 5. Daily counts 

daily_count<-lapply(total_counts_good,function(x){
  x<-x[x[,2]>10,]
  daily_count_keep<-as.data.frame(matrix(NA,nrow=40,ncol=4))
  colnames(daily_count_keep)<-c("Year","Site","Count","Visits")
  list_year<-unique(x[,2])
  for (i in 1:23){
    daily_count<-as.data.frame(matrix(NA,nrow=40,ncol=4))
    colnames(daily_count)<-c("Year","Site","Count","Visits")
    for (j in 1:length(list_year)){
      daily_count$Year[j]<-list_year[j]
      daily_count$Site[j]<-order_good_patches[i]
      temp<-as.data.frame(x[,3][x[,2]==list_year[j] & x[,4]==order_good_patches[i]]) 
      temp.1<-apply(temp,1,FUN=function(x){rbinom(1,x,prob=0.1)})
      daily_count$Count[j]<-sum(temp.1)
      daily_count$Visits[j]<-length(temp.1)
    }
    daily_count_keep<-rbind(daily_count_keep,daily_count)
  }
  daily_count_keep<-daily_count_keep[-c(1),]
  daily_count_keep<-na.omit(daily_count_keep)
  return(daily_count_keep)
})

data_analyze_daily_count<-lapply(daily_count,function(x){data_analyze_daily_count<-merge(x,weather_patches,by=c("Year","Site"))
data_analyze_daily_count$Site<-as.factor(data_analyze_daily_count$Site)
data_analyze_daily_count$Average<-scale(data_analyze_daily_count$Average)
return(data_analyze_daily_count)
})
out_daily_count<-lapply(data_analyze_daily_count,function(x){glm(Count ~ Average + Year + Visits,data = x,family=poisson)})


# 6. Biweekly counts

total_biweekly_keep<-lapply(biweekly_counts_good,function(x){
  total_biweekly_keep<-as.data.frame(matrix(NA,nrow=40,ncol=4))
  colnames(total_biweekly_keep)<-c("Year","Site","TotalCount","Visits")
  list_year<-unique(x[,2])
  x<-na.omit(x) ## if the run finishes early, there will be NA's, remove these
  for (i in 1:23){
    total_biweekly<-as.data.frame(matrix(NA,nrow=40,ncol=4))
    colnames(total_biweekly)<-c("Year","Site","TotalCount","Visits")
    for (j in 1:length(list_year)){
      total_biweekly$Year[j]<-list_year[j]
      total_biweekly$Site[j]<-order_good_patches[i]
      temp<-as.data.frame(x[,3][x[,2]==list_year[j] & x[,4]==order_good_patches[i]]) 
      temp.1<-apply(temp,1,FUN=function(x){rbinom(1,x,prob=0.1)})
      total_biweekly$TotalCount[j]<-sum(temp.1)
      total_biweekly$Visits[j]<-length(temp.1)
    }
    total_biweekly_keep<-rbind(total_biweekly_keep,total_biweekly)
  }
  total_biweekly_keep<-total_biweekly_keep[-c(1),]
  total_biweekly_keep<-na.omit(total_biweekly_keep)
  return(total_biweekly_keep)
})

data_analyze_biweeklyCount<-lapply(total_biweekly_keep,function(x){data_analyze<-merge(x,weather_patches,by=c("Year","Site"))
data_analyze$Site<-as.factor(data_analyze$Site)
data_analyze$Average<-scale(data_analyze$Average)
return(data_analyze)
})

out_biweekly_count<-lapply(data_analyze_biweeklyCount,function(x){glm(TotalCount ~ Average + Year + Visits,data = x,family=poisson)})

# 7. Monthly counts

monthly_counts_keep<-lapply(monthly_counts_good,function(x){
  monthly_counts_keep<-as.data.frame(matrix(NA,nrow=40,ncol=4))
  colnames(monthly_counts_keep)<-c("Year","Site","Counts","Visits")
  list_year<-unique(x[,2])
  for (i in 1:23){
    monthly_counts<-as.data.frame(matrix(NA,nrow=40,ncol=4))
    colnames(monthly_counts)<-c("Year","Site","Counts","Visits")
    for (j in 1:length(list_year)){
      monthly_counts$Year[j]<-list_year[j]
      monthly_counts$Site[j]<-order_good_patches[i]
      temp<-as.data.frame(x[,3][x[,2]==list_year[j] & x[,4]==order_good_patches[i]]) #Need this to happen for every day then add them? 
      temp.1<-apply(temp,1,FUN=function(x){rbinom(1,x,prob=0.1)})
      monthly_counts$Counts[j]<-sum(temp.1)
      monthly_counts$Visits[j]<-length(temp.1)
    }
    monthly_counts_keep<-rbind(monthly_counts_keep,monthly_counts)
  }
  monthly_counts_keep<-monthly_counts_keep[-c(1),]
  monthly_counts_keep<-na.omit(monthly_counts_keep)
  return(monthly_counts_keep)
})

data_analyze_monthly_counts<-lapply(monthly_counts_keep,function(x){data_analyze_monthly_counts<-merge(x,weather_patches,by=c("Year","Site"))
data_analyze_monthly_counts$Site<-as.factor(data_analyze_monthly_counts$Site)
data_analyze_monthly_counts$Average<-scale(data_analyze_monthly_counts$Average)
return(data_analyze_monthly_counts)
})

out_monthly_count<-lapply(data_analyze_monthly_counts,function(x){glm(Counts ~ Average + Year + Visits,data = x,family=poisson)})

# 8. Annual counts 

annual_count_good<-rapply(fix_patches_good,function(x){
  x<-x[x[,2]>10,]
  present<-x[rowSums(x[,-c(1:2)])>0,]
  median1<-tapply(present[,1],present[,2],median)
  median1<-round(median1)
  years<-unique(x[,2])
  total_counts_1<-list()
  for (i in 1:(length(years)-1)){
    temp<-x[x[,2]==years[i],]
    total_counts_1[[i]]<-temp[temp[,1] == median1[i],]
  }
  total_counts<-do.call(rbind,total_counts_1)
  annualcounts_allpatches<-list()
  for (i in 1:23){
    temp<-as.data.frame(total_counts[,(i+2)]) #Need this to happen for every day then add them? 
    temp.1<-apply(temp,1,FUN=function(x){rbinom(1,x,prob=0.1)})
    annualcounts_allpatches[[i]]<-cbind(total_counts[,c(1:2)],temp.1,rep(order_good_patches[i],length(total_counts[,2])))
    colnames(annualcounts_allpatches[[i]])<-c("Day","Year","Count","Site")
  }
  out<-do.call("rbind",annualcounts_allpatches)
  return(out)
},how="list")

data_analyze_annual_count<-lapply(annual_count_good,function(x){data_analyze<-merge(x,weather_patches,by=c("Year","Site"))
data_analyze$Site<-as.factor(data_analyze$Site)
data_analyze$Average<-scale(data_analyze$Average)
return(data_analyze)
})

out_annual_count<-lapply(data_analyze_annual_count,function(x){glm(Count ~ Average + Year,data=x,family=poisson)})

# Summary Table

output<-as.data.frame(matrix(NA,nrow=10,ncol=18))
for(i in 1:30){tryCatch({
  output[i,1]<-tpc_number
  output[i,2]<-i
  temp<-(summary(out_daily_dp[[i]]))
  output[i,3]<-temp$coefficients[2,1]
  output[i,4]<-temp$coefficients[1,1]
  temp<-(summary(out_biweekly_dp[[i]]))
  output[i,5]<-temp$coefficients[2,1]
  output[i,6]<-temp$coefficients[1,1]
  temp<-(summary(out_monthly_dp[[i]]))
  output[i,7]<-temp$coefficients[2,1]
  output[i,8]<-temp$coefficients[1,1]
  temp<-(summary(out_annual_dp[[i]]))
  output[i,9]<-temp$coefficients[2,1]
  output[i,10]<-temp$coefficients[1,1]
  temp<-(summary(out_daily_count[[i]]))
  output[i,11]<-temp$coefficients[2,1]
  output[i,12]<-temp$coefficients[1,1]
  temp<-(summary(out_biweekly_count[[i]]))
  output[i,13]<-temp$coefficients[2,1]
  output[i,14]<-temp$coefficients[1,1]
  temp<-(summary(out_monthly_count[[i]]))
  output[i,15]<-temp$coefficients[2,1]
  output[i,16]<-temp$coefficients[1,1]
  temp<-(summary(out_annual_count[[i]]))
  output[i,17]<-temp$coefficients[2,1]
  output[i,18]<-temp$coefficients[1,1]
}, error=function(e) NULL)
}
colnames(output)<-c("TPC","rep","daily_dp_beta","daily_dp_intercept","biweekly_dp_beta","biweekly_dp_intercept","monthly_dp_beta","monthly_dp_intercept","annual_dp_beta","annual_dp_intercept","daily_count_beta","daily_count_intercept","biweekly_count_beta","biweekly_count_intercept","monthly_count_beta","monthly_count_intercept","annual_count_beta","annual_count_intercept")

# After running your analyses, write the output to a file (modify the filename to reflect the current time set)
  output_filename <- paste0(time_set_name,"_",tpc_directory, "_yrmissing_modelsummary_v2_2.csv")
  
# Assuming you're already constructing the summary table 'output' at this point
  write.table(output, file = output_filename, sep = ",", col.names = TRUE, row.names = FALSE, quote = FALSE)
}


