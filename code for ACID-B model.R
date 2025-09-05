rm(list = ls())
install.packages('usethis')
library(usethis)
library(devtools)
devtools::install_github("cardiomoon/multipleROC")
library(devtools)
devtools::install_github("mdbrown/DecisionCurve")
library(multipleROC)
library(DecisionCurve)
rm(list = ls())
##0.2  
data_dir <- choose.dir(default = "D:/lasso", caption = "D:\\BaiduNetdiskDownload\\20220329.xlsx")


##0.3  
output_dir <- choose.dir(default = "D:/lasso", caption = "D:\\BaiduNetdiskDownload\\20220329.xlsx")


##0.4  
training_dataset_path <- choose.files(default = data_dir, caption = "D:\\BaiduNetdiskDownload\\20220329.xlsx\\training.txt",
                                      multi = TRUE, filters = Filters,
                                      index = nrow(Filters))

 
training_dataset<- read.csv(training_dataset_path, header = TRUE,sep="\t", stringsAsFactors=FALSE)

 
print(paste0("该训练集有 ",dim(training_dataset)[1]," 个样本； ",dim(training_dataset)[2]," 个变量"))

##0.5 training_dataset
validation_dataset_path <- choose.files(default = data_dir, caption = "请选训练集数据文件的txt文件。",
                                        multi = TRUE, filters = Filters,
                                        index = nrow(Filters))

 
validation_dataset<- read.csv(validation_dataset_path, header = TRUE,sep="\t", stringsAsFactors=FALSE)

 
print(paste0("该验证集有 ",dim(validation_dataset)[1]," 个样本； ",dim(validation_dataset)[2]," 个变量"))

 
df <- as.data.frame(training_dataset)
p <- multipleROC(status~APOC2,data=df)
plot_ROC(p,
         show.points = T, 
         show.eta = T, 
         show.sens = T, 
         show.AUC = T, 
         facet = F )
p$auc
p$cutpoint
p$cutoff

###ROC curev
p1 <- multipleROC(status~sex+age+hospital_days+INR+TBIL+K+APOC2+LAC,data=df)
p2 <- multipleROC(status~CTP,data=df)
p3 <- multipleROC(status~MELD,data=df)
p4 <- multipleROC(status~MELDNA,data=df)
p5 <- multipleROC(status~COSSHACLFII,data=df)
#一起显示
plot_ROC(list(p1,p2,p3,p4,p5),
         show.points = T, 
         show.eta = F, 
         show.sens = F, 
         show.AUC = T, 
         facet = F )
plot_ROC(list(p1,p2,p3,p4,p5),
         show.points = T, 
         show.eta = T, 
         show.sens = T, 
         show.AUC = T, 
         facet = T )
#参看验证集
df <- as.data.frame(validation_dataset)
p <- multipleROC(status~APOC2,data=df)
plot_ROC(p,
         show.points = T, 
         show.eta = T, 
         show.sens = T, 
         show.AUC = T, 
         facet = F )
p$auc
p$cutpoint
p$cutoff

###ROC curve
p1 <- multipleROC(status~sex+age+hospital_days+INR+TBIL+K+APOC2+LAC,data=df)
p2 <- multipleROC(status~CTP,data=df)
p3 <- multipleROC(status~MELD,data=df)
p4 <- multipleROC(status~MELDNA,data=df)
p5 <- multipleROC(status~COSSHACLFII,data=df)
# 
plot_ROC(list(p1,p2,p3,p4,p5),
         show.points = T, 
         show.eta = F, 
         show.sens = F, 
         show.AUC = T, 
         facet = F )
plot_ROC(list(p1,p2,p3,p4,p5),
         show.points = T, 
         show.eta = T, 
         show.sens = T, 
         show.AUC = T, 
         facet = T )
install.packages('car')
install.packages('rms')
install.packages('pROC')
install.packages("Hmisc")
install.packages('rmda')

library(Hmisc)
install.packages("carData")
library(carData)
library(car)
library(rms)
library(pROC)
library(rmda)
# 3. Logistic in training_dataset ##########################

##3.1Univariate Logistic regression analysis
ddist <- datadist(training_dataset)
options(datadist='ddist')
 
f_lrm <-lrm(Intestinal.stricture ~ Age+BMI+First.symptoms.4.vs1+Upper.gastrointestinal.tract.involvement+Degree.of.activity+BMI+Previous.drug.history+HGB+DD+lgigE+CRP+ALB+TC, data=training_dataset, x=TRUE, y=TRUE,maxit=1000)
 
print(f_lrm)


##3.2 Multivariate Logistic regression analysis
ddist <- datadist(training_dataset)
options(datadist='ddist')
 f_lrm <-lrm(status ~ sex+age+hospital_days+INR+TBIL+K+APOC2+LAC, data=training_dataset, x=TRUE, y=TRUE,maxit=1000)
 
print(f_lrm)

 
C_index <- rcorrcens(training_dataset$status~predict(f_lrm))
se<-C_index[4]/2#SD
ul<-C_index[1]+1.96*se
dl<-C_index[1]-1.96*se
print(paste0("C指数及其可信区间为：",C_index[1]," (",dl,", ",ul,")"))


################  4.A nomogram was constructed based on the results of multivariate Logistic regression analysis ##########################

ddist <- datadist(training_dataset)
options(datadist='ddist')
 
pdf(file=paste(output_dir, "\\apoc2_nomogram.pdf", sep = ""),width=20,height=10) 
nomogram <- nomogram(f_lrm,fun=function(x)1/(1+exp(-x)), 
                     fun.at = c(0.01,0.1,0.5,0.9,0.99), 
                     funlabel = "Risk of stricture",  
                     lp=F,   
                     conf.int = F, 
                     abbrev = F 
)
 
plot(nomogram)
dev.off()

################  5.Evaluation model (ROC and calibration diagram） ##########################

##5.1 ROC in the training set
pred_f_training<-predict(f_lrm,training_dataset)
pred_f_training<-1/(1+exp(-pred_f_training))
 
modelroc <- roc(training_dataset$status,pred_f_training,ci = TRUE)
 
pdf(file=paste(output_dir, "\\ROC_apoc2_90_training.pdf", sep = ""),width=10,height=10) 
plot(modelroc, print.auc=TRUE, auc.polygon=TRUE, grid=c(0.1, 0.2),
     print.thres=TRUE)
dev.off()

##5.2 ROC in the validation set
pred_f_validation<-predict(f_lrm,validation_dataset)
pred_f_validation<-1/(1+exp(-pred_f_validation))
 
modelroc <- roc(validation_dataset$status,pred_f_validation,ci = TRUE)
 
pdf(file=paste(output_dir, "\\ROC_apoc2_90_testing.pdf", sep = ""),width=10,height=10) 
plot(modelroc, print.auc=TRUE, auc.polygon=TRUE, grid=c(0.1, 0.2),
     print.thres=TRUE)
dev.off()

##5.3 Calibration diagrams in the training set
cal <- calibrate(f_lrm,predy=seq(0, 1.0, length=50),B=1000)#method=c("boot","crossvalidation",".632","randomization")
pdf(file=paste(output_dir, "\\90_calibrate_training.pdf", sep = ""),width=10,height=10) 
plot(cal)
dev.off()


##5.4 Calibration diagrams in the validation set
fit.vad<-lrm(validation_dataset$status~pred_f_validation,data=validation_dataset,x=T,y=T)

pdf(file=paste(output_dir, "\\90_calibrate_testing.pdf", sep = ""),width=10,height=10) 
cal <- calibrate(fit.vad,predy=seq(0, 1, length=50),B=1000)#method=c("boot","crossvalidation",".632","randomization")
plot(cal)
dev.off()

install.packages("rmda")
library(rmda)
#DCA Curve in Training set
pdf(file=paste(output_dir, "\\90_DCA_training.pdf", sep = ""),width=10,height=10) 
DCA_training<- decision_curve(status ~ sex+age+hospital_days+INR+TBIL+K+APOC2+LAC,data = training_dataset 
                              #,policy = "opt-in"
                              ,study.design = 'cohort')
plot_decision_curve(DCA_training,curve.names= c('Nomogram model'))
dev.off()

 
incidence_rate_training_dataset<-table(training_dataset$status)["1"][[1]]/(table(training_dataset$status)["0"][[1]]+table(training_dataset$Intestinal.stricture)["1"][[1]])
 
all_line<-1-(DCA_training$derived.data$thresholds)/incidence_rate_training_dataset
 
data.frame("thresholds" = DCA_training$derived.data$thresholds,"sNB" = DCA_training$derived.data$sNB,"All_line" = all_line)[c(0:100),]



#DCA Curve in validation set
pdf(file=paste(output_dir, "\\90_DCA_testing.pdf", sep = ""),width=10,height=10) 
DCA_validation<- decision_curve(status ~ sex+age+hospital_days+INR+TBIL+K+APOC2+LAC,data = validation_dataset
                                #,policy = "opt-in"
                                ,study.design = 'cohort')
plot_decision_curve(DCA_validation,curve.names= c('Nomogram model'))
dev.off()

 
incidence_rate_validation_dataset<-table(validation_dataset$status)["1"][[1]]/(table(validation_dataset$status)["0"][[1]]+table(validation_dataset$Intestinal.stricture)["1"][[1]])
 
all_line<-1-(DCA_validation$derived.data$thresholds)/incidence_rate_validation_dataset
 
data.frame("thresholds" = DCA_validation$derived.data$thresholds,"sNB" = DCA_training$derived.data$sNB,"All_line" = all_line)[c(0:100),]

 
A8<- decision_curve(status~sex+age+hospital_days+INR+TBIL+K+APOC2+LAC,data = training_dataset, 
                    family = binomial(link ='logit'), 
                    thresholds= seq(0,1, by = 0.01),
                    confidence.intervals =0.95, 
                    study.design = 'cohort') 
CTP<- decision_curve(status~CTP,data = training_dataset, family = binomial(link ='logit'),
                     thresholds= seq(0,1, by = 0.01),
                     confidence.intervals =0.95,study.design ='cohort')
MELD<- decision_curve(status~MELD,data = training_dataset,
                      family = binomial(link='logit'),
                      thresholds= seq(0,1, by = 0.01),
                      confidence.intervals =0.95,study.design ='cohort')
MELDNA<- decision_curve(status~MELDNA,data = training_dataset,
                        family = binomial(link='logit'),
                        thresholds= seq(0,1, by = 0.01),
                        confidence.intervals =0.95,study.design ='cohort')
COSSHACLFII<- decision_curve(status~COSSHACLFII,data = training_dataset,
                             family = binomial(link='logit'),
                             thresholds= seq(0,1, by = 0.01),
                             confidence.intervals =0.95,study.design ='cohort')
List<-list(A8,CTP,MELD,MELDNA,COSSHACLFII)
plot_decision_curve(List,curve.names= c('A8','CTP','MELD','MELDNA','COSSHACLFII'),
                    cost.benefit.axis =FALSE,col = c("#CC3333", "#003399", "#996600", "#FF9900","black"),
                    confidence.intervals =FALSE,standardize = FALSE)
 
A8<- decision_curve(status~sex+age+hospital_days+INR+TBIL+K+APOC2+LAC,data = validation_dataset, 
                    family = binomial(link ='logit') 
                    thresholds= seq(0,1, by = 0.01),
                    confidence.intervals =0.95, 
                    study.design = 'cohort')# 
CTP<- decision_curve(status~CTP,data = validation_dataset, family = binomial(link ='logit'),
                     thresholds= seq(0,1, by = 0.01),
                     confidence.intervals =0.95,study.design ='cohort')
MELD<- decision_curve(status~MELD,data = validation_dataset,
                      family = binomial(link='logit'),
                      thresholds= seq(0,1, by = 0.01),
                      confidence.intervals =0.95,study.design ='cohort')
MELDNA<- decision_curve(status~MELDNA,data = validation_dataset,
                        family = binomial(link='logit'),
                        thresholds= seq(0,1, by = 0.01),
                        confidence.intervals =0.95,study.design ='cohort')
COSSHACLFII<- decision_curve(status~COSSHACLFII,data = validation_dataset,
                             family = binomial(link='logit'),
                             thresholds= seq(0,1, by = 0.01),
                             confidence.intervals =0.95,study.design ='cohort')
List<-list(A8,CTP,MELD,MELDNA,COSSHACLFII)
plot_decision_curve(List,curve.names= c('A8','CTP','MELD','MELDNA','COSSHACLFII'),
                    cost.benefit.axis =FALSE,col = c("#CC3333", "#003399", "#996600", "#FF9900","black"),
                    confidence.intervals =FALSE,standardize = FALSE)
#cox HR 
ddist <- datadist(validation_dataset)
options(datadist='ddist')
 colnames(training_dataset)
f_cph <- cph(Surv(time,status) ~ sex+age+hospital_days+INR+TBIL+K+APOC2+LAC,
             x=T, y=T, surv=T,
             data=training_dataset)
 
print(f_cph)
install.packages('survival')
library(survival)
f_coxph<-coxph(Surv(time,status)~sex+age+hospital_days+INR+TBIL+K+APOC2+LAC,data=training_dataset)
 
summary(f_coxph)