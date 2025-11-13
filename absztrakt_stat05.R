##########################
setwd("~/Statisztika/2022.09.01")
library(knitr)
library(readxl)
stat005 <- read_excel("absztrakt_stat005.xlsx", 
                      col_types = c("numeric", "numeric", "numeric",  "numeric",
                                    "numeric", "numeric", "numeric",  "numeric",
                                    "numeric", "numeric", "numeric",  "numeric", "text", 
                                    "numeric", "numeric", "numeric"))
# View(stat005)
(Nev <- names(stat005))
ujNev <- c("No","FSH","LH","PRL","TT","E2","TTperAMH","AMH", "Inh", "Jobb", "Bal", "Date", "SRR I.","SRR","JBM","Volume")
names(stat005) <- ujNev

###############
#hist(stat004$FSH)
###### nincs adat ki
sta1.2 <- stat005 [is.na(stat005$FSH) == F 
                   & is.na(stat005$LH) == F
                   & is.na(stat005$TT) == F
                   & is.na(stat005$AMH) == F 
                   & is.na(stat005$SRR) == F 
                   & is.na(stat005$Volume) == F,] 

stat005.u <- sta1.2[-c(which(sta1.2$AMH >= 15), which(sta1.2$FSH >= 100)),] 
adat.mind <- stat005.u[,-c(1,12,13,15),]# oszlop ki
# adat.mind <- adat.mind[97:138,]
attach(adat.mind)
names(adat.mind)

# model3<-glm(SRR~ FSH*AMH*TT*LH*TTperAMH*Volume -1,family=binomial)
# summary(model3)
# 
# model4<-glm(SRR ~ FSH + AMH + TT + LH + TTperAMH + Volume + 
#   FSH:AMH + FSH:TT + AMH:TT + FSH:LH + AMH:LH + TT:LH + FSH:TTperAMH + 
#   LH:TTperAMH + FSH:Volume + AMH:Volume + TT:Volume + LH:Volume + 
#   TTperAMH:Volume - 1, family = binomial)
# summary(model4)
# 
# model5<-glm(SRR ~ FSH + AMH + TT + LH + TTperAMH + Volume - 1, family = binomial)
# summary(model5)

model1<-glm(SRR~ FSH*AMH*TT*LH+I(AMH^2)+I(TT^2)+I(FSH^2)+I(LH^2),family=binomial)
summary(model1)

########
model3<-step(model1,direction =  "both")
summary(model3)


model1<-glm(SRR~ FSH*AMH*TT*LH+I(AMH^2)+I(TT^2)+I(FSH^2)+I(LH^2)-1,family=binomial)
summary(model1)

########
model3<-step(model1,direction =  "both")
summary(model3)

model2<-glm(SRR~ + AMH + TT+I(AMH^2)+I(FSH^2)+I(LH^2)+FSH:TT+AMH:TT+AMH:LH-1,family=binomial)
summary(model2)

model4<-glm(SRR~ + AMH + TT+I(AMH^2)+AMH:TT+AMH:LH-1,family=binomial)
summary(model4)

model5<-glm(SRR~ + AMH + TT + LH + FSH + AMH:LH -1,family=binomial)
summary(model5)

model10<-glm(SRR~ FSH*AMH*TT*LH*Volume + I(Volume^2) + I(AMH^2)+I(TT^2)+I(FSH^2)+I(LH^2),family=binomial)
summary(model10)

model11<-step(model10,direction =  "both")
summary(model11)

model21<-glm(SRR~ + AMH + TT+ LH + FSH + Volume + I(Volume^2) + I(AMH^2)+I(FSH^2)+I(LH^2)+FSH:TT+AMH:TT+AMH:LH + FSH:Volume+TT:Volume+ AMH:Volume+LH:Volume -1,family=binomial)
summary(model21)

model41<-glm(SRR~ + AMH + TT+Volume+I(AMH^2)+AMH:TT+AMH:LH + AMH:Volume+TT:Volume-1,family=binomial)
summary(model41)
