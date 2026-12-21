setwd("~/CSUDH Dropbox/AA - RANLAb/PEAS/Data/")
peas<-read.csv("PEAS_Study_Questionnaires_Final.csv")
alex<-read.csv("AlexithymiaSubscales.csv")
alex$DIF<-alex$DIF-1
alex$DDF<-alex$DDF-1
alex$EOT<-alex$EOT-1
peas<-merge(peas,alex,by="ID",all=T)
heart<-read.csv("PEAS_Heartbeat_Data.csv")
colnames(heart)[1]<-"ID"
peas<-merge(peas,heart[,c("ID","Pearson.Corr")],by="ID",all=T)
leas<-read.csv("LEAS_Summary.csv")
leas$LEAS_Total<-rowMeans(leas[,2:3])
leas$LEAS_Total<-rowMeans(leas[,2:3],na.rm = T)
peas<-merge(peas,leas,by="ID")
setwd("~/CSUDH Dropbox/AA - RANLAb/PEAS/Tasks/Heartbeat/Interoceptive Output/Intero Files/")
all<-read.csv("Intero_Longfile.csv")
library(nlme)
all$Activity[which(all$Activity=="Rest")]<-"aRest"
randomhrmod<-lme(slider.responsez~Mean.HeartRatez+Activity,random=~1+Mean.HeartRatez|ID,correlation = corAR1(form = ~ block | ID),data=all,na.action=na.omit)
HRslope<-coefficients(randomhrmod)$Mean.HeartRatez
summary(randomhrmod)
iac<-NULL
iac$ID<-row.names(randomhrmod$coefficients$random$ID)
iac$HRslope<-HRslope
iac<-data.frame(iac)
peas<-merge(peas,iac,by="ID",all=T)
summary(lm(Alexithymia~Pearson.Corr+Age+sex,data=peas))
summary(lm(LEAS_Total~Pearson.Corr+Age+sex,data=peas))
summary(lm(Alexithymia~HRslope+Age+sex,data=peas))
summary(lm(LEAS_Total~HRslope+Age+sex,data=peas))
library(ggplot2)
library(patchwork)
all<-all[-which(is.na(all$Activity)),]
all<-all[-which(all$Activity==""),]
all$Activity[which(all$Activity=="aRest")]<-"Rest"
a<-ggplot(data=peas, aes(x=Pearson.Corr, y=0)) +
  geom_boxplot(width = 0.12, outlier.shape = NA,
               fill = "blue", alpha = 0.9, color = "grey20") +
  geom_jitter(aes(y = -0.08), height = 0.02, width = 0,
              size = 2, alpha = 0.9, color = "blue") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  scale_y_continuous(NULL, breaks = NULL) + xlim(-1,1) +
  labs(x = "Pearson Correlation")+theme_classic() +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank())
b<-ggplot(data=peas, aes(x=HRslope, y=0)) +
  geom_boxplot(width = 0.12, outlier.shape = NA,
               fill = "#2ca25f", alpha = 0.9, color = "grey20") +
  geom_jitter(aes(y = -0.08), height = 0.02, width = 0,
              size = 2, alpha = 0.9, color = "#2ca25f") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  scale_y_continuous(NULL, breaks = NULL) + xlim(-1,1) +
  labs(x = "Random Slope")+theme_classic() +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank())
a/b
az<-ggplot(all,aes(x=Mean.HeartRatez,y=slider.responsez,group=Activity,color=Activity))+geom_point(size = .2)+
  geom_smooth(method=lm)+theme_classic()+xlab("Heart Rate") + ylab("Slider Response")
bz<-ggplot(all,aes(x=block,y=slider.responsez,group=Activity,color=Activity))+geom_point(size = .2) + 
  geom_smooth(method=lm)+theme_classic()+xlim(0,21)+theme(legend.position = "none" ) +xlab("Block") + ylab("Heart Rate")
cz<-ggplot(all,aes(x=block,y=Mean.HeartRatez,group=Activity,color=Activity))+geom_point(size = .2)+geom_smooth(method=lm)+
  theme_classic()+xlim(0,21)+xlab("Block") + ylab("Slider Response")
bz/cz/az

a1<-ggplot(data=peas,aes(x=Alexithymia,y=IAc))+geom_point()+geom_smooth(method=lm)+ylab("Pearson Correlation")+theme_classic()
b1<-ggplot(data=peas,aes(x=LEAS_Total,y=IAc))+geom_point()+geom_smooth(method=lm)+xlab("Emotional Awareness")+ylab("Pearson Correlation")+theme_classic()
a2<-ggplot(data=peas,aes(x=Alexithymia,y=HRslope))+geom_point()+geom_smooth(method=lm)+ylab("Random Slope")+theme_classic()
b2<-ggplot(data=peas,aes(x=LEAS_Total,y=HRslope))+geom_point()+geom_smooth(method=lm)+xlab("Emotional Awareness")+ylab("Random Slope")+theme_classic()
(a1+b1)/(a2+b2)
