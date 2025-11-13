setwd("D:\\Postgraduate materials\\D\\R train\\Negative binomial regression processes data\\richness_180_data")
data=read.csv("180plots_scaled_select_data_variables_habitat_forest_type_character_new.csv",header=T,fileEncoding = "UTF-8")

fun_randomselection=function(data){
  by=0.03333333   
  long_seq=seq(104.2525,109.4242,by=0.03333333)
  lat_seq=seq(24.89975,28.844,by=0.03333333)
  print(long_seq)
  print(lat_seq)
  datanew=data[-(1:180),]
  for(i in 1:length(long_seq)){
    sub=data[which(data$jingdu>long_seq[i] & data$jingdu<(long_seq[i]+by)),]
    for(j in 1:length(lat_seq)){
      subsub=sub[which(sub$weidu>lat_seq[j] & sub$weidu<(lat_seq[j]+by)),]
      if(dim(subsub)[1]==1){
        datanew=rbind(datanew,subsub)
      }
      if(dim(subsub)[1]>1){
        subsubnew=subsub[sample(1:dim(subsub)[1],1),]
        datanew=rbind(datanew,subsubnew)
      }
    }
  }
  return(datanew)
}

fun_contri_0=function(datanew){
  library(MASS)
  nb_0=glm.nb(richness~logarea+long+lat+elev+habitat_type+forest_type,data=datanew)
  nbstep_0=step(nb_0)
  nbresult_0=predict(nbstep_0,type="response")
  rsquare_0=1-(sum((datanew$richness-nbresult_0)^2)/sum((datanew$richness-mean(datanew$richness))^2))
  c_0=nbstep_0$coefficients
  co_0=c_0[c(2:length(c_0))]
  every_0=abs(co_0)
  total_0=sum(every_0)
  contri_0=every_0/total_0*100
  coef_0=data.frame(summary(nbstep_0)$coefficients)
  return(list(nbresult_0,rsquare_0,contri_0,coef_0))
}

fun_contri_cli=function(datanew){
  library(MASS)
  nb_cli=glm.nb(richness~logarea+long+lat+elev+habitat_type+forest_type+
                  Bio2+Bio3+Bio12+Bio19+PET,data=datanew)
  nbstep_cli=step(nb_cli)
  nbresult_cli=predict(nbstep_cli,type="response")
  rsquare_cli=1-(sum((datanew$richness-nbresult_cli)^2)/sum((datanew$richness-mean(datanew$richness))^2))
  c_cli=nbstep_cli$coefficients
  co_cli=c_cli[c(2:length(c_cli))]
  every_cli=abs(co_cli)
  total_cli=sum(every_cli)
  contri_cli=every_cli/total_cli*100
  coef_cli=data.frame(summary(nbstep_cli)$coefficients)
  return(list(nbresult_cli,rsquare_cli,contri_cli,coef_cli))
}

fun_contri_soil=function(datanew){
  library(MASS)
  nb_soil=glm.nb(richness~logarea+long+lat+elev+habitat_type+forest_type+
                   ak+an+ap+bd+cw1+na+ph+por+sa+si+sw1+tk+tn+tp+wh,data=datanew)
  nbstep_soil=step(nb_soil)
  nbresult_soil=predict(nbstep_soil,type="response")
  rsquare_soil=1-(sum((datanew$richness-nbresult_soil)^2)/sum((datanew$richness-mean(datanew$richness))^2))
  c_soil=nbstep_soil$coefficients
  co_soil=c_soil[c(2:length(c_soil))]
  every_soil=abs(co_soil)
  total_soil=sum(every_soil)
  contri_soil=every_soil/total_soil*100
  coef_soil=data.frame(summary(nbstep_soil)$coefficients)
  return(list(nbresult_soil,rsquare_soil,contri_soil,coef_soil))
}

fun_contri_soil_cli=function(datanew){
  library(MASS)
  nb_soil_cli=glm.nb(richness~logarea+long+lat+elev+habitat_type+forest_type+
                       ak+an+ap+bd+cw1+na+ph+por+sa+si+sw1+tk+tn+tp+wh+
                       Bio2+Bio3+Bio12+Bio19+PET,data=datanew)
  nbstep_soil_cli=step(nb_soil_cli)
  nbresult_soil_cli=predict(nbstep_soil_cli,type="response")
  rsquare_soil_cli=1-(sum((datanew$richness-nbresult_soil_cli)^2)/sum((datanew$richness-mean(datanew$richness))^2))
  c_soil_cli=nbstep_soil_cli$coefficients
  co_soil_cli=c_soil_cli[c(2:length(c_soil_cli))]
  every_soil_cli=abs(co_soil_cli)
  total_soil_cli=sum(every_soil_cli)
  contri_soil_cli=every_soil_cli/total_soil_cli*100
  coef_soil_cli=data.frame(summary(nbstep_soil_cli)$coefficients)
  return(list(nbresult_soil_cli,rsquare_soil_cli,contri_soil_cli,coef_soil_cli))
}

fun_contri_soilcli=function(datanew){
  library(MASS)
  nb_soilcli=glm.nb(richness~logarea+long+lat+elev+habitat_type+forest_type+
                      (ak+an+ap+bd+cw1+na+ph+por+sa+si+sw1+tk+tn+tp+wh)*
                      (Bio2+Bio3+Bio12+Bio19+PET),data=datanew)
  nbstep_soilcli=step(nb_soilcli)
  nbresult_soilcli=predict(nbstep_soilcli,type="response")
  rsquare_soilcli=1-(sum((datanew$richness-nbresult_soilcli)^2)/sum((datanew$richness-mean(datanew$richness))^2))
  c_soilcli=nbstep_soilcli$coefficients
  co_soilcli=c_soilcli[c(2:length(c_soilcli))]
  every_soilcli=abs(co_soilcli)
  total_soilcli=sum(every_soilcli)
  contri_soilcli=every_soilcli/total_soilcli*100
  coef_soilcli=data.frame(summary(nbstep_soilcli)$coefficients)
  return(list(nbresult_soilcli,rsquare_soilcli,contri_soilcli,coef_soilcli))
}

fun_total=function(data,re){
  filename_prediction_0=paste("prediction_0_",c(1:re),".csv",sep="")
  filename_rs_0=paste("rs_0_",c(1:re),".csv",sep="")
  filename_contribution_0=paste("contribution_0_",c(1:re),".csv",sep="")
  filename_coefficients_0=paste("coefficients_0_",c(1:re),".csv",sep="")
  
  filename_prediction_cli=paste("prediction_cli_",c(1:re),".csv",sep="")
  filename_rs_cli=paste("rs_cli_",c(1:re),".csv",sep="")
  filename_contribution_cli=paste("contribution_cli_",c(1:re),".csv",sep="")
  filename_coefficients_cli=paste("coefficients_cli_",c(1:re),".csv",sep="")
  
  filename_prediction_soil=paste("prediction_soil_",c(1:re),".csv",sep="")
  filename_rs_soil=paste("rs_soil_",c(1:re),".csv",sep="")
  filename_contribution_soil=paste("contribution_soil_",c(1:re),".csv",sep="")
  filename_coefficients_soil=paste("coefficients_soil_",c(1:re),".csv",sep="")
  
  filename_prediction_soil_cli=paste("prediction_soil_cli_",c(1:re),".csv",sep="")
  filename_rs_soil_cli=paste("rs_soil_cli_",c(1:re),".csv",sep="")
  filename_contribution_soil_cli=paste("contribution_soil_cli_",c(1:re),".csv",sep="")
  filename_coefficients_soil_cli=paste("coefficients_soil_cli_",c(1:re),".csv",sep="")
  
  filename_prediction_soilcli=paste("prediction_soilcli_",c(1:re),".csv",sep="")
  filename_rs_soilcli=paste("rs_soilcli_",c(1:re),".csv",sep="")
  filename_contribution_soilcli=paste("contribution_soilcli_",c(1:re),".csv",sep="")
  filename_coefficients_soilcli=paste("coefficients_soilcli_",c(1:re),".csv",sep="")
  
  for(i in 1:re){
    aa=fun_randomselection(data)
    
    res_0=fun_contri_0(datanew=aa)
    write.csv(res_0[1],file=filename_prediction_0[i],fileEncoding = "GBK")
    write.csv(res_0[2],file=filename_rs_0[i],fileEncoding = "GBK")
    write.csv(res_0[3],file=filename_contribution_0[i],fileEncoding = "GBK")
    write.csv(res_0[4],file=filename_coefficients_0[i],fileEncoding = "GBK")
    
    res_cli=fun_contri_cli(datanew=aa)
    write.csv(res_cli[1],file=filename_prediction_cli[i],fileEncoding = "GBK")
    write.csv(res_cli[2],file=filename_rs_cli[i],fileEncoding = "GBK")
    write.csv(res_cli[3],file=filename_contribution_cli[i],fileEncoding = "GBK")
    write.csv(res_cli[4],file=filename_coefficients_cli[i],fileEncoding = "GBK")
    
    res_soil=fun_contri_soil(datanew=aa)
    write.csv(res_soil[1],file=filename_prediction_soil[i],fileEncoding = "GBK")
    write.csv(res_soil[2],file=filename_rs_soil[i],fileEncoding = "GBK")
    write.csv(res_soil[3],file=filename_contribution_soil[i],fileEncoding = "GBK")
    write.csv(res_soil[4],file=filename_coefficients_soil[i],fileEncoding = "GBK")
    
    res_soil_cli=fun_contri_soil_cli(datanew=aa)
    write.csv(res_soil_cli[1],file=filename_prediction_soil_cli[i],fileEncoding = "GBK")
    write.csv(res_soil_cli[2],file=filename_rs_soil_cli[i],fileEncoding = "GBK")
    write.csv(res_soil_cli[3],file=filename_contribution_soil_cli[i],fileEncoding = "GBK")
    write.csv(res_soil_cli[4],file=filename_coefficients_soil_cli[i],fileEncoding = "GBK")
    
    res_soilcli=fun_contri_soilcli(datanew=aa)
    write.csv(res_soilcli[1],file=filename_prediction_soilcli[i],fileEncoding = "GBK")
    write.csv(res_soilcli[2],file=filename_rs_soilcli[i],fileEncoding = "GBK")
    write.csv(res_soilcli[3],file=filename_contribution_soilcli[i],fileEncoding = "GBK")
    write.csv(res_soilcli[4],file=filename_coefficients_soilcli[i],fileEncoding = "GBK")
    print(i)
  }

}
sw=fun_total(data,re=999)
