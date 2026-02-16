##### 配置环境 #####
setwd("C:/Users/HP/Desktop/UKB_AR")
Sys.setenv(language = "en")
library(dplyr)
library(ggplot2)
library(stringr)
library(stringi)
library(openxlsx)
library(data.table)
library(plyr)
library(lubridate)
library(data.table)
library(tidyverse)
library(car)
library(survival)
library(survminer)
library(gtsummary)
library(tableone)
library(ggpubr)
library(autoReg)
library(gridExtra)
library(patchwork)
library(ggsci)
library(scales)
library(eoffice)
library(glmnet)
library(tibble)
library(viridis)
library(caret)
library(MASS)

##### 加载数据 #####
bd_19_4067 <- readRDS(file = "C:/Users/HP/Desktop/UKB/bd_19_4067.rds")
bd_4079_5057 <- readRDS(file = "C:/Users/HP/Desktop/UKB/bd_4079_5057.rds")
bd_5181_10971 <- readRDS(file = "C:/Users/HP/Desktop/UKB/bd_5181_10971.rds")
bd_12143_20109 <- readRDS(file = "C:/Users/HP/Desktop/UKB/bd_12143_20109.rds")
bd_20110_22700 <- readRDS(file = "C:/Users/HP/Desktop/UKB/bd_20110_22700.rds")
bd_22788_30902 <- readRDS(file = "C:/Users/HP/Desktop/UKB/bd_22788_30902.rds")
bd_40000_105030 <- readRDS(file = "C:/Users/HP/Desktop/UKB/bd_40000_105030.rds")
bd_110005_132605 <- readRDS(file = "C:/Users/HP/Desktop/UKB/bd_110005_132605.rds")
bd_supp <- readRDS(file = "C:/Users/HP/Desktop/UKB/bd_supp.rds")

##### 提取数据 #####
#### 暴露（夜班） ####
work <- bd_5181_10971[c(grep("f.6142\\.",colnames(bd_5181_10971)))]
df1 <- work
df1$ID <- rownames(df1)

night <- bd_19_4067[c(grep("f.826\\.|f.3426\\.",colnames(bd_19_4067)))]
df2 <- night
df2$ID <- rownames(df2)

work2 <- bd_20110_22700[c(grep("f.20119\\.",colnames(bd_20110_22700)))]
df3 <- work2
df3$ID <- rownames(df3)

merged_df <- merge(df1, df2, by = "ID")
merged_df2 <- merge(merged_df, df3, by = "ID")

merged_df2 <- dplyr::rename(merged_df2,
                            "work" = f.6142.0.0, "work2" = f.20119.0.0,
                            "shift" = f.826.0.0, 
                            "night" = f.3426.0.0)

df_night <- merged_df2 %>% filter(grepl("In paid employment or self-employed", work))#排除215316 纳入有偿就业或基线时自雇的参与者287043
df_night <- df_night %>% filter(is.na(work2)) #更正6142中有薪/自雇的答案 排除245 纳入286798

# 分组
df_night$shift <- ifelse(is.na(df_night$shift)|df_night$shift == "Prefer not to answer"|df_night$shift == "Do not know", NA,
                         ifelse(df_night$shift == "Never/rarely", 0, 1))#0为日班，1为轮班
df_night <- df_night %>% filter(!is.na(shift))#排除shift中NA值694 纳入286104

df_night$night <- ifelse(is.na(df_night$night)|df_night$night == "Prefer not to answer"|df_night$night == "Do not know", NA,
                         ifelse(df_night$night == "Never/rarely", 1,
                                ifelse(df_night$night == "Sometimes"|df_night$night == "Usually", 2, 3)))#1为很少夜班，2为经常夜班，3为总是夜班
df_night <- df_night %>% filter(!(is.na(night) & shift == 1))#排除轮班患者（shift=1）night中NA值76 纳入286028 此时night中NA值为日班患者，即shift中0
df_night <- df_night %>% mutate(night = ifelse(is.na(night), 0, night))#此时night中0值为日班患者，即shift中0

df_night <- df_night[c("ID","shift","night")]

df_night <- df_night %>% mutate(
  night = case_when(
    night == 0 ~ "Day workers",
    night == 1 ~ "Shift work, but never or rarely night shifts",
    night == 2 ~ "Irregular shift work including nights",
    night == 3 ~ "Permanent night shift work",
    TRUE ~ as.character(night)))
df_night <- df_night %>% mutate(
  shift = case_when(
    shift == 0 ~ "Day workers",
    shift == 1 ~ "Shift workers",
    TRUE ~ as.character(shift)))
saveRDS(df_night, "df_night.rds")
df_night <- readRDS(file = "df_night.rds")

#### 暴露（睡眠模式）####
Sleep <- bd_19_4067[c(grep("f.1160\\.|f.1180\\.|f.1200\\.|f.1210\\.|f.1220\\.",colnames(bd_19_4067)))]
Sleep <- dplyr::rename(Sleep,
                       "Sleep_duration" = f.1160.0.0,
                       "Chronotype" = f.1180.0.0,
                       "insomnia" = f.1200.0.0,
                       "Snoring" = f.1210.0.0,
                       "Daytime_sleep" = f.1220.0.0)

df <- Sleep
#睡眠时长
df$Score_duration <- ifelse(is.na(df$Sleep_duration)|df$Sleep_duration %in% c(-1,-3), NA,
                            ifelse(df$Sleep_duration >= 7 & df$Sleep_duration < 9, 1,0))

#早晚表型
df$Score_Chronotype <- ifelse(is.na(df$Chronotype)|df$Chronotype == "Prefer not to answer"|df$Chronotype == "Do not know", NA,
                              ifelse(df$Chronotype == "Definitely a 'morning' person" | df$Chronotype == "More a 'morning' than 'evening' person",1,0))
#失眠
df$Score_insomnia <- ifelse(is.na(df$insomnia)|df$insomnia == "Prefer not to answer", NA,
                            ifelse(df$insomnia == "Never/rarely"|df$insomnia =="Sometimes", 1, 0))
#打鼾
df$Score_Snoring <- ifelse(is.na(df$Snoring)|df$Snoring == "Prefer not to answer"|df$Snoring == "Do not know", NA,
                           ifelse(df$Snoring == "No", 1, 0))
#白天嗜睡
df$Score_Daytime_sleep <- ifelse(is.na(df$Daytime_sleep)|df$Daytime_sleep == "Prefer not to answer"|df$Daytime_sleep == "Do not know", NA,
                                 ifelse(df$Daytime_sleep == "Never/rarely"|df$Daytime_sleep =="Sometimes", 1, 0))
table(df$Score_Daytime_sleep)

#处理NA值
#计算df每一行后五列的NA值总数为Num_NA列，
df$Num_NA <- rowSums(is.na(df[,c("Score_duration","Score_Chronotype","Score_insomnia","Score_Snoring","Score_Daytime_sleep")]))

df$Score_sum <- ifelse(df$Num_NA > 0, NA, df$Score_duration + df$Score_Chronotype + df$Score_insomnia + df$Score_Snoring + df$Score_Daytime_sleep)

#根据总分数给出睡眠模式
df$Sleep_Pattern <- ifelse(is.na(df$Score_sum),NA,
                           ifelse(df$Score_sum >= 4, "healthy",
                                  ifelse(df$Score_sum >=2, "intermediate", "poor")))

Sleep_Pattern <- df[c("Sleep_duration","Chronotype","insomnia","Snoring","Daytime_sleep","Score_duration","Score_Chronotype","Score_insomnia","Score_Snoring","Score_Daytime_sleep","Score_sum","Sleep_Pattern")]
Sleep_Pattern$ID <- rownames(Sleep_Pattern)

Sleep_Pattern_nona <- Sleep_Pattern %>% filter(complete.cases(Sleep_Pattern))#还有410575人

saveRDS(Sleep_Pattern_nona,"Sleep_Pattern.rds")
Sleep_Pattern <- readRDS(file = "Sleep_Pattern.rds")

#### 随访时间####
#读取招募相关信息
df <- bd_19_4067[c(grep("f.53\\.|f.54\\.|f.190\\.|f.191\\.",colnames(bd_19_4067)))]
df <- dplyr::rename(df,
                    "Date_Recru" = f.53.0.0,
                    "Center" = f.54.0.0,
                    "Reason_Lost" = f.190.0.0,
                    "Date_Lost" = f.191.0.0)


#看最后一次随访的地区
df$Center_Last <- ifelse( is.na(df$f.54.3.0) == F, df$f.54.3.0,
                          ifelse(is.na(df$f.54.2.0) == F, df$f.54.2.0,
                                 ifelse(is.na(df$f.54.1.0) == F, df$f.54.1.0, df$Center)))

#重编码地区
df$Center_Region <- ifelse(df$Center_Last %in% c(10003,11001:11002,11007:11021,11024:11028), "England",
                           ifelse(df$Center_Last %in% c(11003,11022:11023), "Wales",
                                  ifelse(df$Center_Last %in% c(11004:11006), "Scotland","Unknown")))
table(df$Center_Region)

#根据最后一次随访的地区确定随访时间#10.1002/alz.13439
###最新的参考官网：https://biobank.ndph.ox.ac.uk/ukb/exinfo.cgi?src=Data_providers_and_dates
df$End_Follow <- ifelse(df$Center_Region == "England", as.Date("2022-10-31"),
                        ifelse(df$Center_Region == "Wales", as.Date("2022-05-31"),
                               ifelse(df$Center_Region == "Scotland", as.Date("2022-08-31"),"Unknown")))

df$End_Follow <- as.Date(as.numeric(df$End_Follow))

table(df$Reason_Lost)
#发现有一些是失访的，如果有失访时间的，最后一次随访时间为失访时间
df$End_Follow <- ifelse(is.na(df$Date_Lost) == F, as.Date(df$Date_Lost), as.Date(df$End_Follow))
df$End_Follow <- as.Date(df$End_Follow)

saveRDS(df, "Follow_up.rds")
Follow_up <- readRDS(file = "Follow_up.rds")

#### 全因死亡 ####
##官网死亡信息截止时间为2022年11月30日
Death <- bd_40000_105030[c(grep("40001|40000",colnames(bd_40000_105030)))]
#Date_Death列等于f.40000.0.0和40000.1.0的最小值
Death$Date_Death <- apply(Death[,c("f.40000.0.0","f.40000.1.0")],1,min,na.rm = TRUE)
Death$Dead <- ifelse(is.na(Death$f.40001.0.0)&is.na(Death$f.40001.1.0),0,1)
Death$ID <- rownames(Death)
saveRDS(Death, "Death.rds")
Death <- readRDS(file = "Death.rds")

#### 协变量 ####
base1 <- bd_19_4067[c(grep("f.31\\.",colnames(bd_19_4067)))]
base2 <- bd_5181_10971[c(grep("f.6138\\.",colnames(bd_5181_10971)))]
base3 <- bd_20110_22700[c(grep("f.21000\\.|f.21001\\.|f.20116\\.|f.20117\\.|f.21022\\.",colnames(bd_20110_22700)))]
TDI <- bd_supp[c(grep("f.22189\\.|f.eid",colnames(bd_supp)))]

base_raw <- cbind(base1,base2,base3)
base_raw$ID <- rownames(base_raw)
TDI <- dplyr::rename(TDI, "ID" = f.eid)
base_raw <- merge(base_raw,TDI,by = "ID",all = T)

base_raw <- dplyr::rename(base_raw,
                          "Sex" = f.31.0.0,
                          "Education" = f.6138.0.0,
                          "Ethnicity" = f.21000.0.0,
                          "bmi" = f.21001.0.0,
                          "smoke" = f.20116.0.0,
                          "alcohol" = f.20117.0.0,
                          "Age" = f.21022.0.0,
                          "TDI" = f.22189.0.0)

#给各个协变量定义赋值
df <- base_raw

#性别
sum(is.na(df$Sex))
#年龄
sum(is.na(df$Age))

#种族
df$Ethnicity <- ifelse(df$Ethnicity %in% c("White","British","Irish","Any other white background"), "White",
                       ifelse(df$Ethnicity %in% c("Black or Black British","Caribbean","African","Any other Black background"), "Black or Black British",
                              ifelse(df$Ethnicity %in% c("Chinses","Asian or Asian British","Indian","Pakistani","Bangladeshi","Any other Asian background"), "Asian or Asian British",
                                     ifelse(df$Ethnicity %in% c("White and Black Caribbean","White and Asian","Mixed","White and Black African","Any other mixed background"), "Mixed",
                                            ifelse(df$Ethnicity %in% c("Other ethnic group"), "Other", NA)))))
sum(is.na(df$Ethnicity))

#smoke
df$smoke <- as.character(df$smoke)
df$smoke <- ifelse(df$smoke == "Prefer not to answer"| is.na(df$smoke), NA, df$smoke)
sum(is.na(df$smoke))


#alcohol
df$alcohol <- as.character(df$alcohol)
df$alcohol <- ifelse(df$alcohol == "Prefer not to answer"| is.na(df$alcohol), NA, df$alcohol)
sum(is.na(df$alcohol))

#bmi
sum(is.na(df$bmi))

# 基于百分位数（如低于1%或高于99%）
lower_perc <- quantile(data_nona$bmi, 0.01, na.rm = TRUE)
upper_perc <- quantile(data_nona$bmi, 0.99, na.rm = TRUE)
outliers_perc <- which(data_nona$bmi < lower_perc | data_nona$bmi > upper_perc)

# 定义缩尾函数
winsorize <- function(x, probs = c(0.01, 0.99)) {
  lower <- quantile(x, probs[1], na.rm = TRUE)
  upper <- quantile(x, probs[2], na.rm = TRUE)
  x[x < lower] <- lower
  x[x > upper] <- upper
  return(x)
}

# 应用：对BMI进行1%和99%的缩尾处理
data_nona$bmi_wins <- winsorize(data_nona$bmi, probs = c(0.01, 0.99))

# 检查处理后的效果
summary(data_nona$bmi_wins) # 可以看到最大值和最小值被“拉回”了
#TDI
sum(is.na(df$TDI))

#教育程度 10.1002/alz.13405
df$Education_lev <- ifelse(df$Education == "College or University degree", "High",
                           ifelse(df$Education == "A levels/AS levels or equivalent"|df$Education == "O levels/GCSEs or equivalent", "Intermediate", 
                                  ifelse(df$Education == "Prefer not to answer", NA, "Low")))
sum(is.na(df$Education_lev))

Self_Date <- readRDS(file = "./My_Function/Self_Date.rds")
Self_Rep <- readRDS(file = "./My_Function/Self_Rep.rds")
Recruit_Date <- readRDS(file = "./My_Function/Recruit_Date.rds")
source("./My_Function/My_Function.R")

asthma <- SelfRep("^1111","asthma")
asthma$ID <- rownames(asthma)
asthma <- asthma[, c("ID", "asthma")]
asthma <- subset(asthma, asthma == 1)
df <- merge(df,asthma,by = "ID",all.x = T)
df$asthma <- ifelse(is.na(df$asthma),0,1)

eczema <- SelfRep("^1452","eczema")
eczema$ID <- rownames(eczema)
eczema <- eczema[, c("ID", "eczema")]
eczema <- subset(eczema, eczema == 1)
df <- merge(df,eczema,by = "ID",all.x = T)
df$eczema <- ifelse(is.na(df$eczema),0,1)

allergy <- SelfRep("^1374|^1385|^1386|^1563|^1668|^1562","allergy")
allergy$ID <- rownames(allergy)
allergy <- allergy[, c("ID", "allergy")]
allergy <- subset(allergy, allergy == 1)
df <- merge(df,allergy,by = "ID",all = T)
df$allergy <- ifelse(is.na(df$allergy),0,1)

Covariates <- df[c("Sex","Age","Ethnicity","bmi","TDI","Education_lev","smoke","alcohol","asthma","eczema","allergy","ID")]
saveRDS(Covariates,file = "Covariates.rds")
Covariates <- readRDS("Covariates.rds")

#### 结局（AR） ####
#需要加载以下文件
#disease(ICD9/ICD10诊断及诊断时间，field 41270/41271/41280/41281)
#Self_Date（自我报告时间，20006/20008）（20006癌症 20008非癌症）
#Self_Rep（自我报告病史，20001/20002）（20001癌症 20002非癌症）
#Recruit_Date(入组时间field 53)
disease <- readRDS(file = "./My_Function/disease.rds")
Self_Date <- readRDS(file = "./My_Function/Self_Date.rds")
Self_Rep <- readRDS(file = "./My_Function/Self_Rep.rds")
Recruit_Date <- readRDS(file = "./My_Function/Recruit_Date.rds")
source("./My_Function/My_Function.R")#调用函数文件

#将ICD编码以正则表达式表示
ICD_AR <- "^J301|^J302|^J303|^J304|^4770|^4778|^4779"

#ICDate函数可以根据ICD编码输出病例诊断时间及基线诊断状态###
AR <- ICDate(ICD_AR,"AR")
AR <- AR[!is.na(AR$AR), ]

#SelfRep函数可以根据自我报告编码输出病例诊断时间及基线诊断状态###
AR_Self <- SelfRep("^1387","AR_Self")
AR_Self <- AR_Self[!is.na(AR_Self$AR_Self), ]

#后续根据研究需要合并两个表###
#1代表基线时有疾病，0代表没有疾病
AR$ID <- rownames(AR)
AR_Self$ID <- rownames(AR_Self)
df <- merge(AR, AR_Self, by = "ID", all = T)

saveRDS(df, "AR_final.rds")
AR_final <- readRDS(file = "AR_final.rds")

##### 整合数据 #####
AR_final <- readRDS("AR_final.rds")
Death <- readRDS("Death.rds")
Follow_up <- readRDS("Follow_up.rds")
Covariates <- readRDS("Covariates.rds")

#### 夜班分析 ####
df_night <- readRDS("df_night.rds")
## 合并df_night、AR_final
night_AR <- merge(df_night,AR_final,by = "ID",all.x = T)#286028
night_AR_noself <- night_AR %>% filter(is.na(AR_Self))#排除自我诊断有AR21119 纳入264909
night_AR_nobefore <- night_AR_noself %>% filter(AR != 1|is.na(AR))#排除基线前有AR201 纳入264708
night_AR_nobefore$AR[is.na(night_AR_nobefore$AR)] <- -1
table(night_AR_nobefore$AR,night_AR_nobefore$night)
#Day workers   Shift work, but never or rarely night shifts     Irregular shift work including nights       Permanent night shift work
#-1   216932   2441                                             16747                                       6672
#0    1580     158                                              134                                         44

table(night_AR_nobefore$AR)
#    -1      0 
#262792   1916 

night_AR_nobefore$First_dis <- as.Date(night_AR_nobefore$First_dis)
night_AR_nobefore$f.53.0.0 <- as.Date(night_AR_nobefore$f.53.0.0)
night_AR_nobefore$time <- night_AR_nobefore$First_dis - night_AR_nobefore$f.53.0.0

night_AR_nobefore2 <- night_AR_nobefore %>% filter(time >365|is.na(time))#排除一年内发生AR患者25 剩264683
table(night_AR_nobefore2$AR,night_AR_nobefore2$night)
#     Day workers   Shift work, but never or rarely night shifts       Irregular shift work including nights      Permanent night shift work
#-1      216932           22441                                         16747                                     6672
#0         1560            155                                          133                                       43

table(night_AR_nobefore2$AR)
#-1      0 
#262792   1891

night_AR <- night_AR_nobefore2 %>% dplyr::select(-First_self_Dis, -Recruit,-Recruit_Date,-AR_Self)
night_AR <- dplyr::rename(night_AR,
                          "Date_Recru" = f.53.0.0)

##再合并Follow up、Death和covariates
df_Follow_up <- Follow_up[c("End_Follow")]
df_Follow_up$ID <- rownames(df_Follow_up)
df_Death <- Death[c("Date_Death","Dead","ID")]

df_merge_1 <- merge(night_AR,df_Follow_up,by = "ID", all.x = T)
df_merge_2 <- merge(df_merge_1, df_Death, by = "ID", all.x = T)
df_merge_3 <- merge(df_merge_2, Covariates, by = "ID", all.x = T)

#发现有一些是死亡的，如果有死亡时间的，最后一次随访时间为死亡时间
df_merge_3$End_Follow <- ifelse(is.na(df_merge_3$Date_Death) == F, as.Date(df_merge_3$Date_Death), as.Date(df_merge_3$End_Follow))
df_merge_3$End_Follow <- as.Date(df_merge_3$End_Follow)

#发现入组时间有一些NA值，需要补充
Recruit_Date <- readRDS("./My_Function/Recruit_Date.rds")
df_merge_4 <- merge(df_merge_3,Recruit_Date,by = "ID",all.x = T)
df_merge_4$Date_Recru <- df_merge_4$f.53.0.0
df_merge_4 <- df_merge_4[,c(1:(ncol(df_merge_4)-4))]

saveRDS(df_merge_4, "data_night.rds")
df_ana <- readRDS(file = "data_night.rds")

#### 计算结局 ####
data_AR <- df_ana
#结局赋值
data_AR$AR_Outcome <- ifelse(!is.na(data_AR$First_dis) & data_AR$First_dis <= data_AR$End_Follow, 1, 0)
table(data_AR$AR_Outcome)
#0        1 
#262798   1885

#计算Time_Event
##data_AR的Event_AR列为First_dis和End_Follow的最小值
data_AR$Event_AR <- pmin(as.Date(data_AR$First_dis), as.Date(data_AR$End_Follow), na.rm = T)
data_AR$Time_Event_AR <- data_AR$Event_AR - data_AR$Date_Recru

#### 处理数据 ####
data_AR <- data_AR %>%
  mutate(
    night = as.factor(night),
    AR_Outcome = as.factor(as.character(AR_Outcome)),
    Sex = as.factor(Sex),
    Ethnicity = as.factor(Ethnicity),
    Education_lev = as.factor(Education_lev),
    smoke = as.factor(smoke),
    alcohol = as.factor(alcohol),
    asthma = as.factor(as.character(asthma)),
    allergy = as.factor(as.character(allergy)),
    eczema = as.factor(as.character(eczema)))

summary(data_AR)

###处理缺失值
##用管道符号筛除缺失值
data_nona <- data_AR %>% #这里还有264683人
  filter(complete.cases(Sex))%>%
  filter(complete.cases(Age))%>%
  filter(complete.cases(Ethnicity))%>%
  filter(complete.cases(bmi))%>%
  filter(complete.cases(TDI))%>%
  filter(complete.cases(Education_lev))%>%
  filter(complete.cases(smoke))%>%
  filter(complete.cases(alcohol))
#去掉协变量的缺失值的7738人，最后剩下256945人

data_nona <- data_nona %>%
  mutate(
    Sex = factor(Sex,ordered = FALSE))

table(data_nona$AR_Outcome)
#0      1 
#255145   1800 

table(data_nona$night,data_nona$AR_Outcome)
#Day workers                                  211054   1487
#Irregular shift work including nights         16093    132
#Permanent night shift work                     6392     39
#Shift work, but never or rarely night shifts  21606    142

saveRDS(data_nona, "data_nona_night.rds")
data_nona <- readRDS(file = "data_nona_night.rds")

##### Tableone ####
data_nona$Time_Follow2 <-time_length(
  interval(data_nona$Date_Recru, data_nona$Event_AR),
  unit = "year"
)

#选取需要的列制作Tableone
Tableone <- data_nona[c("night","AR_Outcome","Time_Follow2","Sex","Age","Ethnicity","bmi","TDI","Education_lev","smoke","alcohol","asthma","eczema","allergy")]
Tab <- CreateTableOne(data = Tableone, strata = "night", test = T, addOverall = T,smd = T)
Tab_Print <- print(Tab, quote = F, noSpaces = TRUE, printToggle = FALSE,nonnormal = c("Time_Follow2"))
write.csv(Tab_Print, file = "./Tableone_night.csv")

##### cox回归 #####
#进行cox回归分析
#模型一(简单模型或单因素模型)
data_nona$night <- relevel(data_nona$night, ref = "Day workers")
fit_AR_0 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~night, data = data_nona)
summary(fit_AR_0)
AR_cox_0 <- tbl_regression(fit_AR_0, exponentiate = TRUE)
AR_cox_0
#输出cox结果
AR_cox_0 %>%
  as_gt() %>%
  gt::gtsave(filename = "AR_cox_0_night.html")

fit_AR_1 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~night + Sex + Age, data = data_nona)
summary(fit_AR_1)
AR_cox_1 <- tbl_regression(fit_AR_1, exponentiate = TRUE)
AR_cox_1
#输出cox结果
AR_cox_1 %>%
  as_gt() %>%
  gt::gtsave(filename = "AR_cox_1_night.html")

##模型2(加入协变量的复杂模型)
fit_AR_2 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ night + Sex + Age + Ethnicity + alcohol + bmi + smoke + TDI + Education_lev, data = data_nona)
summary(fit_AR_2)
AR_cox_2 <- tbl_regression(fit_AR_2, exponentiate = TRUE)
AR_cox_2
#输出cox结果
AR_cox_2 %>%
  as_gt() %>%
  gt::gtsave(filename = "AR_cox_2_night.html")

##模型3(加入协变量的复杂模型)
fit_AR_3 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ night + Sex + Age + Ethnicity + alcohol + bmi + smoke + TDI + Education_lev + asthma + allergy + eczema, data = data_nona)
summary(fit_AR_3)
AR_cox_3 <- tbl_regression(fit_AR_3, exponentiate = TRUE)
AR_cox_3
#输出cox结果
AR_cox_3 %>%
  as_gt() %>%
  gt::gtsave(filename = "AR_cox_3_night.html")

#检验比例风险模型PH假设####
##因为样本量一般比较大，这个结果的p值往往比较小，所以pH假设主要看残差散点图是否与x轴平行即可
cox_zph_AR_0 <- cox.zph(fit_AR_0)
zphplot_AR_0 <- ggcoxzph(cox_zph_AR_0)
ggsave(".//zphplot_AR_0_night.png", width = 10,height = 10,arrangeGrob(grobs = zphplot_AR_0))
cox_zph_AR_1 <- cox.zph(fit_AR_1)
zphplot_AR_1 <- ggcoxzph(cox_zph_AR_1)
ggsave(".//zphplot_AR_1_night.png", width = 10,height = 10,arrangeGrob(grobs = zphplot_AR_1))
cox_zph_AR_2 <- cox.zph(fit_AR_2)
zphplot_AR_2 <- ggcoxzph(cox_zph_AR_2)
ggsave(".//zphplot_AR_2_night.png", width = 20,height = 20, arrangeGrob(grobs = zphplot_AR_2))
cox_zph_AR_3 <- cox.zph(fit_AR_3)
zphplot_AR_3 <- ggcoxzph(cox_zph_AR_3)
ggsave(".//zphplot_AR_3_night.png", width = 20,height = 20, arrangeGrob(grobs = zphplot_AR_3))

###计算VIF####
# 加载必要包
library(survival)
library(car)

# 计算VIF
vif_values <- vif(fit_AR_3)
print(vif_values)

#GVIF Df GVIF^(1/(2*Df))
#night         1.078471  3        1.012670
#Sex           1.032938  1        1.016335
#Age           1.065274  1        1.032121
#Ethnicity     1.183527  4        1.021286
#alcohol       1.096081  2        1.023200
#bmi           1.046580  1        1.023025
#smoke         1.075839  2        1.018443
#TDI           1.111557  1        1.054304
#Education_lev 1.089466  2        1.021653
#asthma        1.019668  1        1.009786
#allergy       1.011598  1        1.005782
#eczema        1.016079  1        1.008008

##### 睡眠模式分析 ####
Sleep_Pattern <- readRDS("Sleep_Pattern.rds")

## 合并Sleep_Pattern、AR_final
sleep_AR <- merge(Sleep_Pattern,AR_final,by = "ID",all.x = T)#410575
sleep_AR_noself <- sleep_AR %>% filter(is.na(AR_Self))#排除自我诊断有AR26596 纳入383979
sleep_AR_nobefore <- sleep_AR_noself %>% filter(AR != 1|is.na(AR))#排除基线前有AR287 纳入383692
sleep_AR_nobefore$AR[is.na(sleep_AR_nobefore$AR)] <- -1
table(sleep_AR_nobefore$AR,sleep_AR_nobefore$Sleep_Pattern)
#     healthy intermediate   poor
#-1  221459       150207   9226
#0     1496         1218     86

table(sleep_AR_nobefore$AR)
#-1      0 
#380892   2800 

sleep_AR_nobefore$First_dis <- as.Date(sleep_AR_nobefore$First_dis)
sleep_AR_nobefore$f.53.0.0 <- as.Date(sleep_AR_nobefore$f.53.0.0)
sleep_AR_nobefore$time <- sleep_AR_nobefore$First_dis - sleep_AR_nobefore$f.53.0.0

sleep_AR_nobefore2 <- sleep_AR_nobefore %>% filter(time >365|is.na(time))#排除一年内发生AR患者38 剩383654
table(sleep_AR_nobefore2$AR,sleep_AR_nobefore2$Sleep_Pattern)
#     Evening Intermediate Morning
#-1  221459       150207   9226
#0     1476         1203     83

table(sleep_AR_nobefore2$AR)
#-1      0 
#380892   2762

sleep_AR <- sleep_AR_nobefore2 %>% dplyr::select(-First_self_Dis, -Recruit,-Recruit_Date,-AR_Self)
sleep_AR <- dplyr::rename(sleep_AR,
                          "Date_Recru" = f.53.0.0)

##再合并Follow up、Death和covariates
df_Follow_up <- Follow_up[c("End_Follow")]
df_Follow_up$ID <- rownames(df_Follow_up)
df_Death <- Death[c("Date_Death","Dead","ID")]

df_merge_1 <- merge(sleep_AR,df_Follow_up,by = "ID", all.x = T)
df_merge_2 <- merge(df_merge_1, df_Death, by = "ID", all.x = T)
df_merge_3 <- merge(df_merge_2, Covariates, by = "ID", all.x = T)

#发现有一些是死亡的，如果有死亡时间的，最后一次随访时间为死亡时间
df_merge_3$End_Follow <- ifelse(is.na(df_merge_3$Date_Death) == F, as.Date(df_merge_3$Date_Death), as.Date(df_merge_3$End_Follow))
df_merge_3$End_Follow <- as.Date(df_merge_3$End_Follow)

#发现入组时间有一些NA值，需要补充
Recruit_Date <- readRDS("./My_Function/Recruit_Date.rds")
df_merge_4 <- merge(df_merge_3,Recruit_Date,by = "ID",all.x = T)
df_merge_4$Date_Recru <- df_merge_4$f.53.0.0
df_merge_4 <- df_merge_4[,c(1:(ncol(df_merge_4)-4))]

saveRDS(df_merge_4, "data_sleep.rds")
df_ana <- readRDS(file = "data_sleep.rds")

#### 计算结局 ####
data_AR <- df_ana
#结局赋值
data_AR$AR_Outcome <- ifelse(!is.na(data_AR$First_dis) & data_AR$First_dis <= data_AR$End_Follow, 1, 0)
table(data_AR$AR_Outcome)
#     0      1 
#380897   2757 

#计算Time_Event
##data_AR的Event_AR列为First_dis和End_Follow的最小值
data_AR$Event_AR <- pmin(as.Date(data_AR$First_dis), as.Date(data_AR$End_Follow), na.rm = T)
data_AR$Time_Event_AR <- data_AR$Event_AR - data_AR$Date_Recru

#### 处理数据 ####
data_AR <- data_AR %>%
  mutate(
    Chronotype = as.factor(Chronotype),
    insomnia = as.factor(insomnia),
    Snoring = as.factor(Snoring),
    Daytime_sleep = as.factor(Daytime_sleep),
    Score_Chronotype = as.factor(as.character(Score_Chronotype)),
    Score_duration = as.factor(as.character(Score_duration)),
    Score_Snoring = as.factor(as.character(Score_Snoring)),
    Score_Daytime_sleep = as.factor(as.character(Score_Daytime_sleep)),
    Score_insomnia = as.factor(as.character(Score_insomnia)),
    Score_sum = as.factor(as.character(Score_sum)),
    Sleep_Pattern = as.factor(Sleep_Pattern),
    AR_Outcome = as.factor(as.character(AR_Outcome)),
    Sex = as.factor(Sex),
    Ethnicity = as.factor(Ethnicity),
    Education_lev = as.factor(Education_lev),
    smoke = as.factor(smoke),
    alcohol = as.factor(alcohol),
    asthma = as.factor(as.character(asthma)),
    eczema = as.factor(as.character(eczema)),
    allergy = as.factor(as.character(allergy)))
summary(data_AR)

###处理缺失值
##用管道符号筛除缺失值
data_nona <- data_AR %>% #这里还有383654人
  filter(complete.cases(Sex))%>%
  filter(complete.cases(Age))%>%
  filter(complete.cases(Ethnicity))%>%
  filter(complete.cases(bmi))%>%
  filter(complete.cases(TDI))%>%
  filter(complete.cases(Education_lev))%>%
  filter(complete.cases(smoke))%>%
  filter(complete.cases(alcohol))
#去掉协变量的缺失值的8982人，最后剩下374672人

data_nona <- data_nona %>%
  mutate(
    Sex = factor(Sex,ordered = FALSE))

table(data_nona$AR_Outcome)
#     0      1 
#371999   2673 

table(data_nona$Sleep_Pattern,data_nona$AR_Outcome)
#0      1
#healthy      216545   1438
#intermediate 146479   1156
#poor           8975     79

saveRDS(data_nona, "data_nona_sleep.rds")
data_nona <- readRDS(file = "data_nona_sleep.rds")

##### Tableone ####
data_nona$Time_Follow2 <-time_length(
  interval(data_nona$Date_Recru, data_nona$Event_AR),
  unit = "year"
)

#选取需要的列制作Tableone
Tableone <- data_nona[c("Sleep_Pattern","AR_Outcome","Time_Follow2","Sex","Age","Ethnicity","bmi","TDI","Education_lev","smoke","alcohol","asthma","eczema","allergy")]
Tab <- CreateTableOne(data = Tableone, strata = "Sleep_Pattern", test = T, addOverall = T,smd = T)
Tab_Print <- print(Tab, quote = F, noSpaces = TRUE, printToggle = FALSE,nonnormal = c("Time_Follow2"))
write.csv(Tab_Print, file = "./Tableone_sleep.csv")

##### cox回归 #####
#按3分类模式####
#模型0(或单因素模型)
data_nona$Sleep_Pattern <- relevel(data_nona$Sleep_Pattern, ref = "healthy")
fit_AR_0 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~Sleep_Pattern, data = data_nona)
summary(fit_AR_0)
AR_cox_0 <- tbl_regression(fit_AR_0, exponentiate = TRUE)
AR_cox_0
#输出cox结果
AR_cox_0 %>%
  as_gt() %>%
  gt::gtsave(filename = "AR_cox_0_sleep.html")

#模型一(简单模型)
fit_AR_1 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~Sleep_Pattern + Sex + Age, data = data_nona)
summary(fit_AR_1)
AR_cox_1 <- tbl_regression(fit_AR_1, exponentiate = TRUE)
AR_cox_1
#输出cox结果
AR_cox_1 %>%
  as_gt() %>%
  gt::gtsave(filename = "AR_cox_1_sleep.html")

##模型2(加入协变量的复杂模型)
fit_AR_2 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern + Sex + Age + Ethnicity + alcohol + bmi + smoke + TDI + Education_lev, data = data_nona)
summary(fit_AR_2)
AR_cox_2 <- tbl_regression(fit_AR_2, exponentiate = TRUE)
AR_cox_2
#输出cox结果
AR_cox_2 %>%
  as_gt() %>%
  gt::gtsave(filename = "AR_cox_2_sleep.html")

##模型3(加入协变量的复杂模型)
fit_AR_3 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern + Sex + Age + Ethnicity + alcohol + bmi + smoke + TDI + Education_lev + asthma + allergy + eczema, data = data_nona)
summary(fit_AR_3)
AR_cox_3 <- tbl_regression(fit_AR_3, exponentiate = TRUE)
AR_cox_3
#输出cox结果
AR_cox_3 %>%
  as_gt() %>%
  gt::gtsave(filename = "AR_cox_3_sleep.html")

#3分类趋势（每减1级）####
data_nona$Sleep_Pattern2 <- ifelse(data_nona$Sleep_Pattern == "healthy",1,
                                   ifelse(data_nona$Sleep_Pattern == "intermediate",2,3))
#模型0(或单因素模型)
fit_AR_0 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~Sleep_Pattern2, data = data_nona)
summary(fit_AR_0)
AR_cox_0 <- tbl_regression(fit_AR_0, exponentiate = TRUE)
AR_cox_0
#输出cox结果
AR_cox_0 %>%
  as_gt() %>%
  gt::gtsave(filename = "AR_cox_0_sleeptrend.html")

#模型一(简单模型)
fit_AR_1 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~Sleep_Pattern2 + Sex + Age, data = data_nona)
summary(fit_AR_1)
AR_cox_1 <- tbl_regression(fit_AR_1, exponentiate = TRUE)
AR_cox_1
#输出cox结果
AR_cox_1 %>%
  as_gt() %>%
  gt::gtsave(filename = "AR_cox_1_sleeptrend.html")

##模型2(加入协变量的复杂模型)
fit_AR_2 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern2 + Sex + Age + Ethnicity + alcohol + bmi + smoke + TDI + Education_lev, data = data_nona)
summary(fit_AR_2)
AR_cox_2 <- tbl_regression(fit_AR_2, exponentiate = TRUE)
AR_cox_2
#输出cox结果
AR_cox_2 %>%
  as_gt() %>%
  gt::gtsave(filename = "AR_cox_2_sleeptrend.html")

##模型3(加入协变量的复杂模型)
fit_AR_3 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern2 + Sex + Age + Ethnicity + alcohol + bmi + smoke + TDI + Education_lev + asthma + allergy + eczema, data = data_nona)
summary(fit_AR_3)
AR_cox_3 <- tbl_regression(fit_AR_3, exponentiate = TRUE)
AR_cox_3
#输出cox结果
AR_cox_3 %>%
  as_gt() %>%
  gt::gtsave(filename = "AR_cox_3_sleeptrend.html")

#5个同时纳入####
#Chronotype
table(data_nona$Chronotype,data_nona$AR_Outcome)
data_nona <- data_nona %>%
  mutate(
    Chronotype = factor(Chronotype,ordered = FALSE))
data_nona$Chronotype <- relevel(data_nona$Chronotype, ref = "Definitely a 'morning' person")
table(data_nona$Chronotype)
#Definitely a 'morning' person    More a 'morning' than 'evening' person 
#101881                                    133816 
#More an 'evening' than a 'morning' person            Definitely an 'evening' person 
#106347                                     32628
table(data_nona$Chronotype,data_nona$AR_Outcome)
#0      1
#Definitely a 'morning' person             101183    698
#More a 'morning' than 'evening' person    132872    944
#More an 'evening' than a 'morning' person 105605    742
#Definitely an 'evening' person             32339    289

#Sleep_duration
data_nona$Sleep_duration1 <- ifelse(data_nona$Sleep_duration <=6,"<=6",
                                    ifelse(data_nona$Sleep_duration <=8,"7-8",">=9"))
table(data_nona$insomnia,data_nona$AR_Outcome)
data_nona <- data_nona %>%
  mutate(
    Sleep_duration1 = factor(Sleep_duration1,ordered = FALSE))
data_nona$Sleep_duration1 <- relevel(data_nona$Sleep_duration1, ref = "7-8")
table(data_nona$Sleep_duration1)
#7-8    <=6    >=9 
#255270  90436  28966
table(data_nona$Sleep_duration1,data_nona$AR_Outcome)
#0      1
#7-8 253534   1736
#<=6  89715    721
#>=9  28750    216

#insomnia
table(data_nona$insomnia,data_nona$AR_Outcome)
data_nona <- data_nona %>%
  mutate(
    insomnia = factor(insomnia,ordered = FALSE))
data_nona$insomnia <- relevel(data_nona$insomnia, ref = "Never/rarely")
table(data_nona$insomnia)
#Never/rarely       Sometimes             Usually 
#91190               178847               104635
table(data_nona$insomnia,data_nona$AR_Outcome)
#0      1
#Never/rarely  90624    566
#Sometimes    177569   1278
#Usually      103806    829

#Snoring
table(data_nona$Snoring,data_nona$AR_Outcome)
data_nona <- data_nona %>%
  mutate(
    Snoring = factor(Snoring,ordered = FALSE))
data_nona$Snoring <- relevel(data_nona$Snoring, ref = "No")
table(data_nona$Snoring)
#    No    Yes 
#235814 138858
table(data_nona$Snoring,data_nona$AR_Outcome)
#0      1
#No  234199   1615
#Yes 137800   1058

#Daytime_sleep
table(data_nona$Daytime_sleep,data_nona$AR_Outcome)
data_nona <- data_nona %>%
  mutate(
    Daytime_sleep = as.character(Daytime_sleep))
data_nona$Daytime_sleep1 <- ifelse(data_nona$Daytime_sleep == "Often"|data_nona$Daytime_sleep == "All of the time","Often/All of the time",data_nona$Daytime_sleep)
data_nona <- data_nona %>%
  mutate(
    Daytime_sleep1 = factor(Daytime_sleep1,ordered = FALSE))
data_nona$Daytime_sleep1 <- relevel(data_nona$Daytime_sleep1, ref = "Never/rarely")
table(data_nona$Daytime_sleep1)
#Never/rarely Often/All of the time             Sometimes 
#285785                 10160                 78727
table(data_nona$Daytime_sleep1,data_nona$AR_Outcome)
#0      1
#Never/rarely          283789   1996
#Often/All of the time  10080     80
#Sometimes              78130    597


#模型0(或单因素模型)
fit_AR_0 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~Chronotype + Sleep_duration1 + insomnia + Snoring + Daytime_sleep1, data = data_nona)
summary(fit_AR_0)
AR_cox_0 <- tbl_regression(fit_AR_0, exponentiate = TRUE)
AR_cox_0
#输出cox结果
AR_cox_0 %>%
  as_gt() %>%
  gt::gtsave(filename = "AR_cox_0_all_sleep.html")

#模型一(简单模型)
fit_AR_1 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~Chronotype + Sleep_duration1 + insomnia + Snoring + Daytime_sleep1 + Sex + Age, data = data_nona)
summary(fit_AR_1)
AR_cox_1 <- tbl_regression(fit_AR_1, exponentiate = TRUE)
AR_cox_1
#输出cox结果
AR_cox_1 %>%
  as_gt() %>%
  gt::gtsave(filename = "AR_cox_1_all_sleep.html")

##模型2(加入协变量的复杂模型)
fit_AR_2 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Chronotype + Sleep_duration1 + insomnia + Snoring + Daytime_sleep1 + Sex + Age + Ethnicity + alcohol + bmi + smoke + TDI + Education_lev, data = data_nona)
summary(fit_AR_2)
AR_cox_2 <- tbl_regression(fit_AR_2, exponentiate = TRUE)
AR_cox_2
#输出cox结果
AR_cox_2 %>%
  as_gt() %>%
  gt::gtsave(filename = "AR_cox_2_all_sleep.html")

##模型3(加入协变量的复杂模型)
fit_AR_3 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Chronotype + Sleep_duration1 + insomnia + Snoring + Daytime_sleep1 + Sex + Age + Ethnicity + alcohol + bmi + smoke + TDI + Education_lev + asthma + allergy + eczema, data = data_nona)
summary(fit_AR_3)
AR_cox_3 <- tbl_regression(fit_AR_3, exponentiate = TRUE)
AR_cox_3
#输出cox结果
AR_cox_3 %>%
  as_gt() %>%
  gt::gtsave(filename = "AR_cox_3_all_sleep.html")

#检验比例风险模型PH假设####
# 3分类模式
##因为样本量一般比较大，这个结果的p值往往比较小，所以pH假设主要看残差散点图是否与x轴平行即可
cox_zph_AR_0 <- cox.zph(fit_AR_0)
zphplot_AR_0 <- ggcoxzph(cox_zph_AR_0)
ggsave(".//zphplot_AR_0_sleep.png", width = 10,height = 10,arrangeGrob(grobs = zphplot_AR_0))
cox_zph_AR_1 <- cox.zph(fit_AR_1)
zphplot_AR_1 <- ggcoxzph(cox_zph_AR_1)
ggsave(".//zphplot_AR_1_sleep.png", width = 10,height = 10,arrangeGrob(grobs = zphplot_AR_1))
cox_zph_AR_2 <- cox.zph(fit_AR_2)
zphplot_AR_2 <- ggcoxzph(cox_zph_AR_2)
ggsave(".//zphplot_AR_2_sleep.png", width = 20,height = 20, arrangeGrob(grobs = zphplot_AR_2))
cox_zph_AR_3 <- cox.zph(fit_AR_3)
zphplot_AR_3 <- ggcoxzph(cox_zph_AR_3)
ggsave(".//zphplot_AR_3_sleep.png", width = 20,height = 20, arrangeGrob(grobs = zphplot_AR_3))

#计算VIF####
# 加载必要包
library(survival)
library(car)

# 3分类模式
vif_values <- vif(fit_AR_3)
print(vif_values)

#GVIF Df GVIF^(1/(2*Df))
#Sleep_Pattern 1.044669  2        1.010985
#Sex           1.030366  1        1.015069
#Age           1.091290  1        1.044648
#Ethnicity     1.165513  4        1.019330
#alcohol       1.098485  2        1.023761
#bmi           1.073780  1        1.036234
#smoke         1.099891  2        1.024088
#TDI           1.131070  1        1.063518
#Education_lev 1.096959  2        1.023405
#asthma        1.021147  1        1.010518
#allergy       1.011379  1        1.005673
#eczema        1.014577  1        1.007262

##### 生存曲线 ####
data_nona <- data_nona %>%
  mutate(
    Sleep_Pattern = factor(Sleep_Pattern,
                           levels = c("healthy", "intermediate", "poor")))
sfit_AR_1 <- survfit(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern, data = data_nona)
p <- ggsurvplot(sfit_AR_1,#生存对象
                conf.int=T,#显示置信区间
                fun = "cumhaz",#呈现累及发生率
                title ="Allergy rhinitis",#标题
                font.title = c(15, "bold", "black"),#主标题字体
                palette = c("#003C67FF","#EFC000FF","#A73030FF"),#分组配色
                ###X轴
                xlab = "Time (Days)",#X轴标签
                font.x = c(15, "bold","black"),#X轴标题字体
                break.time.by = 730,#X轴时间间隔
                xlim = c(0, 5800),#Y轴范围
                ###Y轴
                ylab = "Cumulative hazard",#Y轴标签
                ylim = c(0, 0.0125),#Y轴范围
                font.y = c(15,"bold", "black"),#y轴标题的字体大小，颜色
                pval=F,#不显示P值
                censor.shape="|", #censor的形状
                censor.size = 1, #censor的大小
                legend.lab = c("Healthy","Intermediate","Poor"),#图例标签
                legend = "top",#图例位置x
                legend.title="Sleep patterns",#图例标题
                legend.fontsize = 15,#图例字体大小
                risk.table= TRUE,#显示风险表
                risk.table.title = "",#风险表标题
                risk.table.height = 0.25,#风险表高度
                risk.table.fontsize = 5)#风险表字体大小
p

p$plot <- p$plot +theme(axis.text.y = element_text(face = "bold",size = 15),#Y轴字体
                        axis.text.x = element_text(face = "bold",size = 15),#X轴字体
                        axis.title.x =element_blank(),#X轴标题
                        legend.text = element_text(face = "bold",size = 15),#图例标题字体
                        legend.title = element_text(face = "bold",size = 15))#图例字体

p$table <- p$table + theme(plot.title = element_blank(),title = element_text(face = "bold", size = 15)) +
  theme(axis.title.y = element_blank()) +#去掉副标题
  theme(axis.title.x = element_text(face = "bold",size = 15),axis.text.x = element_text(face = "bold",size = 15))#X轴字体
p
p2 <- p$plot/p$table + plot_layout(heights = c(5, 1))#合并图表
p2

####RCS（睡眠时长）####
# 加载必要的包
library(survival)
library(rms)      # 用于限制性立方样条和cph函数
library(ggplot2)  # 用于绘图
library(splines)  # 备用方法

table(data_nona$Sleep_duration)

# 定义上下限
lower_limit <- 4
upper_limit <- 11

data_nona$sleep_winsor <- data_nona$Sleep_duration
data_nona$sleep_winsor[data_nona$Sleep_duration < lower_limit] <- lower_limit
data_nona$sleep_winsor[data_nona$Sleep_duration > upper_limit] <- upper_limit

# 1. 准备数据并设置数据分布信息
# 创建数据分布对象（rms包要求）
ddist <- datadist(data_nona)
options(datadist = "ddist")  # 设置全局选项

# 2. 构建带限制性立方样条的Cox模型
# 使用3个节点的样条函数（可根据数据情况调整）
fit_rcs <- cph(
  Surv(Time_Event_AR, AR_Outcome == 1) ~ rcs(sleep_winsor,3) +
    Sex + Age + Ethnicity + alcohol + bmi + smoke + TDI + 
    Education_lev + asthma + allergy + eczema,
  data = data_nona,
  x = TRUE, y = TRUE  # 保留详细数据用于预测
)

# 3. 检验非线性趋势
# 使用ANOVA检验样条函数的非线性部分
anova_results <- anova(fit_rcs)
print(anova_results)

# 提取P值用于绘图标注
p_nonlinear <- format(anova_results[" Nonlinear", "P"], digits = 3)
p_overall <- format(anova_results["sleep_winsor", "P"], digits = 3)

# 4. 创建预测数据集
# 定义睡眠时长的范围
sleep_range <- seq(lower_limit, upper_limit, length.out = 200)

# 创建预测数据集 - 固定其他协变量为典型值
pred_data <- data.frame(sleep_winsor = sleep_range)

# 设置其他协变量为典型值（中位数/众数）
covariates <- list(
  Sex = names(sort(table(data_nona$Sex), decreasing = TRUE))[1],
  Age = median(data_nona$Age, na.rm = TRUE),
  Ethnicity = names(sort(table(data_nona$Ethnicity), decreasing = TRUE))[1],
  alcohol = names(sort(table(data_nona$alcohol), decreasing = TRUE))[1],
  bmi = median(data_nona$bmi, na.rm = TRUE),
  smoke = names(sort(table(data_nona$smoke), decreasing = TRUE))[1],
  TDI = median(data_nona$TDI, na.rm = TRUE),
  Education_lev = names(sort(table(data_nona$Education_lev), decreasing = TRUE))[1],
  asthma = names(sort(table(data_nona$asthma), decreasing = TRUE))[1],
  allergy = names(sort(table(data_nona$allergy), decreasing = TRUE))[1],
  eczema = names(sort(table(data_nona$eczema), decreasing = TRUE))[1]
)

# 将协变量添加到预测数据集
pred_data <- cbind(pred_data, as.data.frame(covariates))

# 5. 计算预测值及其置信区间
# 使用Predict函数计算风险比
predictions <- Predict(
  fit_rcs, 
  sleep_winsor = pred_data$sleep_winsor,
  fun = exp,  # 转换为风险比  
  ref.zero = TRUE
)

# 6. 可视化剂量反应关系
# 创建专业图表
ggplot(predictions, aes(x = sleep_winsor, y = yhat)) +
  geom_line(linewidth = 1, color = "#2c7bb6") +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.2, fill = "#2c7bb6") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red") +
  
  # 添加P值注释到左上角
  annotate("text", 
           x = 6.5,
           y = 1.75,
           label = paste("P-overall =", p_overall, "\nP-nonlinear =", p_nonlinear),
           hjust = 0, vjust = 1, size = 4.5, fontface = "bold") +
  
  # 坐标轴和标签
  labs(
    x = "Sleep Duration (hours/day)",
    y = "Hazard Ratio (95% CI)"
  ) +
  
  # 修改横坐标刻度
  scale_x_continuous(
    breaks = c(4, 5, 6, 7, 8, 9, 10, 11),
    labels = c("≤4", "5", "6", "7", "8", "9", "10", "≥11")
  ) +
  
  # 主题设置 - 移除网格
  theme_classic(base_size = 14) +
  theme(
    axis.title = element_text(face = "bold", size = 14),
    axis.text = element_text(size = 12),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5),
    # 移除所有网格线
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    # 隐藏图表标题和副标题
    plot.caption = element_blank(),
    plot.subtitle = element_blank(),
  )

#### 交互作用 ####
#####3分类####
data_nona$Age_lev <- ifelse(data_nona$Age <60,"<60",">=60")
data_nona$bmi_lev <- ifelse(data_nona$bmi <25,"<24.9",
                            ifelse(data_nona$bmi <30,"25-30",">=30"))
data_nona$Ethnicity_lev <- ifelse(data_nona$Ethnicity == "White","White","Other")

library(tidyverse)
# 计算四分位点
tdi_quantiles <- quantile(data_nona$TDI, probs = c(0, 0.25, 0.5, 0.75, 1), na.rm = TRUE)
# 按四分位数分组（左开右闭区间）
data_nona$TDI_lev <- cut(data_nona$TDI,
                         breaks = tdi_quantiles,
                         labels = c("Q1", "Q2", "Q3", "Q4"),  # 标签对应1-4组
                         include.lowest = TRUE)

#无交互项的模型
fit0 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern + Sex + Age + Ethnicity_lev + alcohol + bmi + smoke + TDI + Education_lev + asthma + allergy + eczema, data = data_nona)
#添加交互项（即 Sleep_Pattern * Sex）
fit1 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern * Sex + Sleep_Pattern + Sex + Age + Ethnicity_lev + alcohol + bmi + smoke + TDI + Education_lev + asthma + allergy + eczema, data = data_nona)
summary(fit1)
AIC(fit1)
#采用似然比检验
anova(fit0,fit1,test="Chisq")

##依次更改交互项，计算p值
#Sleep_Pattern * Sex  0.1265
#Sleep_Pattern * Age_lev  0.4815
#Sleep_Pattern * Ethnicity_lev  0.3857
#Sleep_Pattern * alcohol  0.632
#Sleep_Pattern * bmi_lev  0.01184 *
#Sleep_Pattern * smoke  0.9076
#Sleep_Pattern * TDI_lev  0.05893
#Sleep_Pattern * Education_lev  0.4501
#Sleep_Pattern * asthma   0.3861 
#Sleep_Pattern * allergy  0.1984
#Sleep_Pattern * eczema  0.0625

p_raw <- c(0.1265, 0.4815, 0.3857, 0.632, 0.01184,0.9076,0.05893,0.4501,0.3861,0.1984,0.0625)
p_fdr <- p.adjust(p_raw, method = "fdr")
p_fdr
#0.3478750 0.5885000 0.5885000 0.6952000 0.1302400 0.9076000 0.2291667 0.5885000 0.5885000 0.4364800 0.2291667

#### 亚组分析 ####
#bmi分层####
table(data_nona$bmi_lev)
df_bmi1 <- subset(data_nona,bmi_lev == "<24.9")
df_bmi2 <- subset(data_nona,bmi_lev == "25-30")
df_bmi3 <- subset(data_nona,bmi_lev == ">=30")

table(data_nona$Sleep_Pattern,data_nona$bmi_lev)
#<24.9  >=30 25-30
#healthy      81832 43798 92353
#intermediate 40333 43601 63701
#poor          1640  3936  3478

fit_bmi1 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern + Sex + Age + Ethnicity + alcohol + smoke + TDI + Education_lev + asthma + allergy + eczema , data = df_bmi1)
fit_bmi2 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern + Sex + Age + Ethnicity + alcohol + smoke + TDI + Education_lev + asthma + allergy + eczema , data = df_bmi2)
fit_bmi3 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern + Sex + Age + Ethnicity + alcohol + smoke + TDI + Education_lev + asthma + allergy + eczema , data = df_bmi3)

summary(fit_bmi1)
fit_bmi1 <- tbl_regression(fit_bmi1, exponentiate = TRUE)
fit_bmi1
#输出cox结果
fit_bmi1 %>%
  as_gt() %>%
  gt::gtsave(filename = "fit_bmi1.html")

summary(fit_bmi2)
fit_bmi2 <- tbl_regression(fit_bmi2, exponentiate = TRUE)
fit_bmi2
#输出cox结果
fit_bmi2 %>%
  as_gt() %>%
  gt::gtsave(filename = "fit_bmi2.html")

summary(fit_bmi3)
fit_bmi3 <- tbl_regression(fit_bmi3, exponentiate = TRUE)
fit_bmi3
#输出cox结果
fit_bmi3 %>%
  as_gt() %>%
  gt::gtsave(filename = "fit_bmi3.html")

#性别分层####
table(data_nona$Sex)
df_sexf <- subset(data_nona,Sex == "Female")
df_sexm <- subset(data_nona,Sex == "Male")

table(data_nona$Sleep_Pattern,data_nona$Sex)
#Female   Male
#healthy      125215  92768
#intermediate  76819  70816
#poor           4628   4426

fit_1 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern + bmi + Age + Ethnicity + alcohol + smoke + TDI + Education_lev + asthma + allergy + eczema , data = df_sexf)
fit_2 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern + bmi + Age + Ethnicity + alcohol + smoke + TDI + Education_lev + asthma + allergy + eczema , data = df_sexm)

summary(fit_1)
fit_1 <- tbl_regression(fit_1, exponentiate = TRUE)
fit_1
#输出cox结果
fit_1 %>%
  as_gt() %>%
  gt::gtsave(filename = "fit_sexf.html")

summary(fit_2)
fit_2 <- tbl_regression(fit_2, exponentiate = TRUE)
fit_2
#输出cox结果
fit_2 %>%
  as_gt() %>%
  gt::gtsave(filename = "fit_sexm.html")

#年龄分层####
table(data_nona$Age_lev)
df_1 <- subset(data_nona,Age_lev == "<60")
df_2 <- subset(data_nona,Age_lev == ">=60")

table(data_nona$Sleep_Pattern,data_nona$Age_lev)
#<60   >=60
#healthy      123431  94552
#intermediate  82292  65343
#poor           5207   3847

fit_1 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern + bmi + Sex + Ethnicity + alcohol + smoke + TDI + Education_lev + asthma + allergy + eczema , data = df_1)
fit_2 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern + bmi + Sex + Ethnicity + alcohol + smoke + TDI + Education_lev + asthma + allergy + eczema , data = df_2)

summary(fit_1)
fit_1 <- tbl_regression(fit_1, exponentiate = TRUE)
fit_1
#输出cox结果
fit_1 %>%
  as_gt() %>%
  gt::gtsave(filename = "fit_agey.html")

summary(fit_2)
fit_2 <- tbl_regression(fit_2, exponentiate = TRUE)
fit_2
#输出cox结果
fit_2 %>%
  as_gt() %>%
  gt::gtsave(filename = "fit_ageo.html")

#种族分层####
table(data_nona$Ethnicity_lev)
df_1 <- subset(data_nona,Ethnicity_lev == "White")
df_2 <- subset(data_nona,Ethnicity_lev == "Other")

table(data_nona$Sleep_Pattern,data_nona$Ethnicity_lev)
#Other  White
#healthy        9428 208555
#intermediate   6921 140714
#poor            577   8477

fit_1 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern + bmi + Sex + Age + alcohol + smoke + TDI + Education_lev + asthma + allergy + eczema , data = df_1)
fit_2 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern + bmi + Sex + Age + alcohol + smoke + TDI + Education_lev + asthma + allergy + eczema , data = df_2)

summary(fit_1)
fit_1 <- tbl_regression(fit_1, exponentiate = TRUE)
fit_1
#输出cox结果
fit_1 %>%
  as_gt() %>%
  gt::gtsave(filename = "fit_white.html")

summary(fit_2)
fit_2 <- tbl_regression(fit_2, exponentiate = TRUE)
fit_2
#输出cox结果
fit_2 %>%
  as_gt() %>%
  gt::gtsave(filename = "fit_other.html")

#饮酒分层####
table(data_nona$alcohol)
df_1 <- subset(data_nona,alcohol == "Current")
df_2 <- subset(data_nona,alcohol == "Never")
df_3 <- subset(data_nona,alcohol == "Previous")

table(data_nona$Sleep_Pattern,data_nona$alcohol)
#Current  Never Previous
#healthy       201867   9162     6954
#intermediate  136425   5792     5418
#poor            8138    405      511

fit_1 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern + bmi + Sex + Age + Ethnicity + smoke + TDI + Education_lev + asthma + allergy + eczema , data = df_1)
fit_2 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern + bmi + Sex + Age + Ethnicity + smoke + TDI + Education_lev + asthma + allergy + eczema , data = df_2)
fit_3 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern + bmi + Sex + Age + Ethnicity + smoke + TDI + Education_lev + asthma + allergy + eczema , data = df_3)

summary(fit_1)
fit_1 <- tbl_regression(fit_1, exponentiate = TRUE)
fit_1
#输出cox结果
fit_1 %>%
  as_gt() %>%
  gt::gtsave(filename = "fit_alcoholC.html")

summary(fit_2)
fit_2 <- tbl_regression(fit_2, exponentiate = TRUE)
fit_2
#输出cox结果
fit_2 %>%
  as_gt() %>%
  gt::gtsave(filename = "fit_alcoholN.html")

summary(fit_3)
fit_3 <- tbl_regression(fit_3, exponentiate = TRUE)
fit_3
#输出cox结果
fit_2 %>%
  as_gt() %>%
  gt::gtsave(filename = "fit_alcoholP.html")

#吸烟分层####
table(data_nona$smoke)
df_1 <- subset(data_nona,smoke == "Current")
df_2 <- subset(data_nona,smoke == "Never")
df_3 <- subset(data_nona,smoke == "Previous")

table(data_nona$Sleep_Pattern,data_nona$smoke)
#Current  Never Previous
#healthy        18787 125671    73525
#intermediate   19357  72913    55365
#poor            1656   3809     3589

fit_1 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern + bmi + Sex + Age + Ethnicity + alcohol + TDI + Education_lev + asthma + allergy + eczema , data = df_1)
fit_2 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern + bmi + Sex + Age + Ethnicity + alcohol + TDI + Education_lev + asthma + allergy + eczema , data = df_2)
fit_3 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern + bmi + Sex + Age + Ethnicity + alcohol + TDI + Education_lev + asthma + allergy + eczema , data = df_3)

summary(fit_1)
fit_1 <- tbl_regression(fit_1, exponentiate = TRUE)
fit_1
#输出cox结果
fit_1 %>%
  as_gt() %>%
  gt::gtsave(filename = "fit_smokeC.html")

summary(fit_2)
fit_2 <- tbl_regression(fit_2, exponentiate = TRUE)
fit_2
#输出cox结果
fit_2 %>%
  as_gt() %>%
  gt::gtsave(filename = "fit_smokeN.html")

summary(fit_3)
fit_3 <- tbl_regression(fit_3, exponentiate = TRUE)
fit_3
#输出cox结果
fit_3 %>%
  as_gt() %>%
  gt::gtsave(filename = "fit_smokeP.html")

#TDI分层####
table(data_nona$TDI_lev)
df_1 <- subset(data_nona,TDI_lev == "Q1")
df_2 <- subset(data_nona,TDI_lev == "Q2")
df_3 <- subset(data_nona,TDI_lev == "Q3")
df_4 <- subset(data_nona,TDI_lev == "Q4")

table(data_nona$Sleep_Pattern,data_nona$TDI_lev)
#Q1    Q2    Q3    Q4
#healthy      57031 56002 54271 50679
#intermediate 35277 35714 36927 39717
#poor          1750  1922  2215  3167

fit_1 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern + bmi + Sex + Age + Ethnicity + alcohol + smoke + Education_lev + asthma + allergy + eczema , data = df_1)
fit_2 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern + bmi + Sex + Age + Ethnicity + alcohol + smoke + Education_lev + asthma + allergy + eczema , data = df_2)
fit_3 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern + bmi + Sex + Age + Ethnicity + alcohol + smoke + Education_lev + asthma + allergy + eczema , data = df_3)
fit_4 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern + bmi + Sex + Age + Ethnicity + alcohol + smoke + Education_lev + asthma + allergy + eczema , data = df_4)

summary(fit_1)
fit_1 <- tbl_regression(fit_1, exponentiate = TRUE)
fit_1
#输出cox结果
fit_1 %>%
  as_gt() %>%
  gt::gtsave(filename = "fit_q1.html")

summary(fit_2)
fit_2 <- tbl_regression(fit_2, exponentiate = TRUE)
fit_2
#输出cox结果
fit_2 %>%
  as_gt() %>%
  gt::gtsave(filename = "fit_q2.html")

summary(fit_3)
fit_3 <- tbl_regression(fit_3, exponentiate = TRUE)
fit_3
#输出cox结果
fit_3 %>%
  as_gt() %>%
  gt::gtsave(filename = "fit_q3.html")

summary(fit_4)
fit_4 <- tbl_regression(fit_4, exponentiate = TRUE)
fit_4
#输出cox结果
fit_4 %>%
  as_gt() %>%
  gt::gtsave(filename = "fit_q4.html")

#教育分层####
table(data_nona$Education_lev)
df_1 <- subset(data_nona,Education_lev == "High")
df_2 <- subset(data_nona,Education_lev == "Intermediate")
df_3 <- subset(data_nona,Education_lev == "Low")

table(data_nona$Sleep_Pattern,data_nona$Education_lev)
#High Intermediate   Low
#healthy      75654        71318 71011
#intermediate 43220        48998 55417
#poor          2147         2886  4021

fit_1 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern + bmi + Sex + Age + Ethnicity + alcohol + smoke + TDI + asthma + allergy + eczema , data = df_1)
fit_2 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern + bmi + Sex + Age + Ethnicity + alcohol + smoke + TDI + asthma + allergy + eczema , data = df_2)
fit_3 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern + bmi + Sex + Age + Ethnicity + alcohol + smoke + TDI + asthma + allergy + eczema , data = df_3)

summary(fit_1)
fit_1 <- tbl_regression(fit_1, exponentiate = TRUE)
fit_1
#输出cox结果
fit_1 %>%
  as_gt() %>%
  gt::gtsave(filename = "fit_educationH.html")

summary(fit_2)
fit_2 <- tbl_regression(fit_2, exponentiate = TRUE)
fit_2
#输出cox结果
fit_2 %>%
  as_gt() %>%
  gt::gtsave(filename = "fit_educationI.html")

summary(fit_3)
fit_3 <- tbl_regression(fit_3, exponentiate = TRUE)
fit_3
#输出cox结果
fit_3 %>%
  as_gt() %>%
  gt::gtsave(filename = "fit_educationL.html")

#哮喘分层####
table(data_nona$asthma)
df_1 <- subset(data_nona,asthma == "0")
df_2 <- subset(data_nona,asthma == "1")

table(data_nona$Sleep_Pattern,data_nona$asthma)
#0      1
#healthy      198058  19925
#intermediate 131281  16354
#poor           7700   1354

fit_1 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern + bmi + Sex + Age + Ethnicity + alcohol + smoke + TDI + Education_lev + allergy + eczema , data = df_1)
fit_2 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern + bmi + Sex + Age + Ethnicity + alcohol + smoke + TDI + Education_lev + allergy + eczema , data = df_2)

summary(fit_1)
fit_1 <- tbl_regression(fit_1, exponentiate = TRUE)
fit_1
#输出cox结果
fit_1 %>%
  as_gt() %>%
  gt::gtsave(filename = "fit_asthma0.html")

summary(fit_2)
fit_2 <- tbl_regression(fit_2, exponentiate = TRUE)
fit_2
#输出cox结果
fit_2 %>%
  as_gt() %>%
  gt::gtsave(filename = "fit_asthma1.html")

#过敏分层####
table(data_nona$allergy)
df_1 <- subset(data_nona,allergy == "0")
df_2 <- subset(data_nona,allergy == "1")

table(data_nona$Sleep_Pattern,data_nona$allergy)
#0      1
#healthy      213300   4683
#intermediate 144195   3440
#poor           8818    236

fit_1 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern + bmi + Sex + Age + Ethnicity + alcohol + smoke + TDI + Education_lev + asthma + eczema , data = df_1)
fit_2 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern + bmi + Sex + Age + Ethnicity + alcohol + smoke + TDI + Education_lev + asthma + eczema , data = df_2)

summary(fit_1)
fit_1 <- tbl_regression(fit_1, exponentiate = TRUE)
fit_1
#输出cox结果
fit_1 %>%
  as_gt() %>%
  gt::gtsave(filename = "fit_allergy0.html")

summary(fit_2)
fit_2 <- tbl_regression(fit_2, exponentiate = TRUE)
fit_2
#输出cox结果
fit_2 %>%
  as_gt() %>%
  gt::gtsave(filename = "fit_allergy1.html")

#湿疹分层####
table(data_nona$eczema)
df_1 <- subset(data_nona,eczema == "0")
df_2 <- subset(data_nona,eczema == "1")

table(data_nona$Sleep_Pattern,data_nona$eczema)
#0      1
#healthy      212947   5036
#intermediate 143970   3665
#poor           8805    249

fit_1 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern + bmi + Sex + Age + Ethnicity + alcohol + smoke + TDI + Education_lev + asthma + allergy , data = df_1)
fit_2 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern + bmi + Sex + Age + Ethnicity + alcohol + smoke + TDI + Education_lev + asthma + allergy , data = df_2)

summary(fit_1)
fit_1 <- tbl_regression(fit_1, exponentiate = TRUE)
fit_1
#输出cox结果
fit_1 %>%
  as_gt() %>%
  gt::gtsave(filename = "fit_eczema0.html")

summary(fit_2)
fit_2 <- tbl_regression(fit_2, exponentiate = TRUE)
fit_2
#输出cox结果
fit_2 %>%
  as_gt() %>%
  gt::gtsave(filename = "fit_eczema1.html")

#####NMR####
NMR <- bd_22788_30902[c(grep("f.23474\\.|f.23475\\.|f.23476\\.|f.23477\\.|f.23460\\.|f.23479\\.|f.23440\\.|f.23439\\.|f.23441\\.|f.23433\\.|f.23432\\.|f.23431\\.|f.23484\\.|f.23526\\.|f.23561\\.|f.23533\\.|f.23498\\.|f.23568\\.|f.23540\\.|f.23505\\.|f.23575\\.|f.23547\\.|f.23512\\.|f.23554\\.|f.23491\\.|f.23519\\.|f.23580\\.|f.23610\\.|f.23635\\.|f.23615\\.|f.23590\\.|f.23640\\.|f.23620\\.|f.23595\\.|f.23645\\.|f.23625\\.|f.23600\\.|f.23630\\.|f.23585\\.|f.23605\\.|f.23485\\.|f.23418\\.|f.23527\\.|f.23417\\.|f.23562\\.|f.23534\\.|f.23499\\.|f.23569\\.|f.23541\\.|f.23506\\.|f.23576\\.|f.23548\\.|f.23513\\.|f.23416\\.|f.23555\\.|f.23492\\.|f.23520\\.|f.23581\\.|f.23611\\.|f.23636\\.|f.23616\\.|f.23591\\.|f.23641\\.|f.23621\\.|f.23596\\.|f.23646\\.|f.23626\\.|f.23601\\.|f.23631\\.|f.23586\\.|f.23606\\.|f.23473\\.|f.23404\\.|f.23481\\.|f.23430\\.|f.23523\\.|f.23429\\.|f.23558\\.|f.23530\\.|f.23495\\.|f.23565\\.|f.23537\\.|f.23502\\.|f.23572\\.|f.23544\\.|f.23509\\.|f.23428\\.|f.23551\\.|f.23488\\.|f.23516\\.|f.23478\\.|f.23443\\.|f.23450\\.|f.23457\\.|f.23486\\.|f.23422\\.|f.23528\\.|f.23421\\.|f.23563\\.|f.23535\\.|f.23500\\.|f.23570\\.|f.23542\\.|f.23507\\.|f.23577\\.|f.23549\\.|f.23514\\.|f.23420\\.|f.23556\\.|f.23493\\.|f.23521\\.|f.23582\\.|f.23612\\.|f.23637\\.|f.23617\\.|f.23592\\.|f.23642\\.|f.23622\\.|f.23597\\.|f.23647\\.|f.23627\\.|f.23602\\.|f.23632\\.|f.23587\\.|f.23607\\.|f.23470\\.|f.20280\\.|f.23461\\.|f.23462\\.|f.23480\\.|f.23406\\.|f.23463\\.|f.23465\\.|f.23405\\.|f.23471\\.|f.23466\\.|f.23449\\.|f.23456\\.|f.23447\\.|f.23454\\.|f.23444\\.|f.23451\\.|f.23445\\.|f.23459\\.|f.23452\\.|f.23468\\.|f.23437\\.|f.23434\\.|f.23483\\.|f.23414\\.|f.23525\\.|f.23413\\.|f.23560\\.|f.23532\\.|f.23497\\.|f.23567\\.|f.23539\\.|f.23504\\.|f.23574\\.|f.23546\\.|f.23511\\.|f.23412\\.|f.23553\\.|f.23490\\.|f.23518\\.|f.23579\\.|f.23609\\.|f.23634\\.|f.23614\\.|f.23589\\.|f.23639\\.|f.23619\\.|f.23594\\.|f.23644\\.|f.23624\\.|f.23599\\.|f.23629\\.|f.23584\\.|f.23604\\.|f.23446\\.|f.23458\\.|f.23453\\.|f.23472\\.|f.23402\\.|f.23448\\.|f.23455\\.|f.20281\\.|f.23438\\.|f.23400\\.|f.23401\\.|f.23436\\.|f.23464\\.|f.23427\\.|f.23415\\.|f.23442\\.|f.23419\\.|f.23482\\.|f.23426\\.|f.23524\\.|f.23425\\.|f.23559\\.|f.23531\\.|f.23496\\.|f.23423\\.|f.23566\\.|f.23538\\.|f.23503\\.|f.23573\\.|f.23545\\.|f.23510\\.|f.23424\\.|f.23552\\.|f.23489\\.|f.23517\\.|f.23411\\.|f.23407\\.|f.23487\\.|f.23410\\.|f.23529\\.|f.23409\\.|f.23564\\.|f.23536\\.|f.23501\\.|f.23571\\.|f.23543\\.|f.23508\\.|f.23578\\.|f.23550\\.|f.23515\\.|f.23408\\.|f.23557\\.|f.23494\\.|f.23522\\.|f.23435\\.|f.23583\\.|f.23613\\.|f.23638\\.|f.23618\\.|f.23593\\.|f.23643\\.|f.23623\\.|f.23598\\.|f.23648\\.|f.23628\\.|f.23603\\.|f.23633\\.|f.23588\\.|f.23608\\.|f.23469\\.|f.23403\\.|f.23467\\.",colnames(bd_22788_30902)))]#用正则表达式提取原始数据
NMR$ID <- rownames(NMR)

NMR <- dplyr::rename(NMR,
                     "m23474" = f.23474.0.0,
                     "m23475" = f.23475.0.0,
                     "m23476" = f.23476.0.0,
                     "m23477" = f.23477.0.0,
                     "m23460" = f.23460.0.0,
                     "m23479" = f.23479.0.0,
                     "m23440" = f.23440.0.0,
                     "m23439" = f.23439.0.0,
                     "m23441" = f.23441.0.0,
                     "m23433" = f.23433.0.0,
                     "m23432" = f.23432.0.0,
                     "m23431" = f.23431.0.0,
                     "m23484" = f.23484.0.0,
                     "m23526" = f.23526.0.0,
                     "m23561" = f.23561.0.0,
                     "m23533" = f.23533.0.0,
                     "m23498" = f.23498.0.0,
                     "m23568" = f.23568.0.0,
                     "m23540" = f.23540.0.0,
                     "m23505" = f.23505.0.0,
                     "m23575" = f.23575.0.0,
                     "m23547" = f.23547.0.0,
                     "m23512" = f.23512.0.0,
                     "m23554" = f.23554.0.0,
                     "m23491" = f.23491.0.0,
                     "m23519" = f.23519.0.0,
                     "m23580" = f.23580.0.0,
                     "m23610" = f.23610.0.0,
                     "m23635" = f.23635.0.0,
                     "m23615" = f.23615.0.0,
                     "m23590" = f.23590.0.0,
                     "m23640" = f.23640.0.0,
                     "m23620" = f.23620.0.0,
                     "m23595" = f.23595.0.0,
                     "m23645" = f.23645.0.0,
                     "m23625" = f.23625.0.0,
                     "m23600" = f.23600.0.0,
                     "m23630" = f.23630.0.0,
                     "m23585" = f.23585.0.0,
                     "m23605" = f.23605.0.0,
                     "m23485" = f.23485.0.0,
                     "m23418" = f.23418.0.0,
                     "m23527" = f.23527.0.0,
                     "m23417" = f.23417.0.0,
                     "m23562" = f.23562.0.0,
                     "m23534" = f.23534.0.0,
                     "m23499" = f.23499.0.0,
                     "m23569" = f.23569.0.0,
                     "m23541" = f.23541.0.0,
                     "m23506" = f.23506.0.0,
                     "m23576" = f.23576.0.0,
                     "m23548" = f.23548.0.0,
                     "m23513" = f.23513.0.0,
                     "m23416" = f.23416.0.0,
                     "m23555" = f.23555.0.0,
                     "m23492" = f.23492.0.0,
                     "m23520" = f.23520.0.0,
                     "m23581" = f.23581.0.0,
                     "m23611" = f.23611.0.0,
                     "m23636" = f.23636.0.0,
                     "m23616" = f.23616.0.0,
                     "m23591" = f.23591.0.0,
                     "m23641" = f.23641.0.0,
                     "m23621" = f.23621.0.0,
                     "m23596" = f.23596.0.0,
                     "m23646" = f.23646.0.0,
                     "m23626" = f.23626.0.0,
                     "m23601" = f.23601.0.0,
                     "m23631" = f.23631.0.0,
                     "m23586" = f.23586.0.0,
                     "m23606" = f.23606.0.0,
                     "m23473" = f.23473.0.0,
                     "m23404" = f.23404.0.0,
                     "m23481" = f.23481.0.0,
                     "m23430" = f.23430.0.0,
                     "m23523" = f.23523.0.0,
                     "m23429" = f.23429.0.0,
                     "m23558" = f.23558.0.0,
                     "m23530" = f.23530.0.0,
                     "m23495" = f.23495.0.0,
                     "m23565" = f.23565.0.0,
                     "m23537" = f.23537.0.0,
                     "m23502" = f.23502.0.0,
                     "m23572" = f.23572.0.0,
                     "m23544" = f.23544.0.0,
                     "m23509" = f.23509.0.0,
                     "m23428" = f.23428.0.0,
                     "m23551" = f.23551.0.0,
                     "m23488" = f.23488.0.0,
                     "m23516" = f.23516.0.0,
                     "m23478" = f.23478.0.0,
                     "m23443" = f.23443.0.0,
                     "m23450" = f.23450.0.0,
                     "m23457" = f.23457.0.0,
                     "m23486" = f.23486.0.0,
                     "m23422" = f.23422.0.0,
                     "m23528" = f.23528.0.0,
                     "m23421" = f.23421.0.0,
                     "m23563" = f.23563.0.0,
                     "m23535" = f.23535.0.0,
                     "m23500" = f.23500.0.0,
                     "m23570" = f.23570.0.0,
                     "m23542" = f.23542.0.0,
                     "m23507" = f.23507.0.0,
                     "m23577" = f.23577.0.0,
                     "m23549" = f.23549.0.0,
                     "m23514" = f.23514.0.0,
                     "m23420" = f.23420.0.0,
                     "m23556" = f.23556.0.0,
                     "m23493" = f.23493.0.0,
                     "m23521" = f.23521.0.0,
                     "m23582" = f.23582.0.0,
                     "m23612" = f.23612.0.0,
                     "m23637" = f.23637.0.0,
                     "m23617" = f.23617.0.0,
                     "m23592" = f.23592.0.0,
                     "m23642" = f.23642.0.0,
                     "m23622" = f.23622.0.0,
                     "m23597" = f.23597.0.0,
                     "m23647" = f.23647.0.0,
                     "m23627" = f.23627.0.0,
                     "m23602" = f.23602.0.0,
                     "m23632" = f.23632.0.0,
                     "m23587" = f.23587.0.0,
                     "m23607" = f.23607.0.0,
                     "m23470" = f.23470.0.0,
                     "m23461" = f.23461.0.0,
                     "m23462" = f.23462.0.0,
                     "m23480" = f.23480.0.0,
                     "m23406" = f.23406.0.0,
                     "m23463" = f.23463.0.0,
                     "m23465" = f.23465.0.0,
                     "m23405" = f.23405.0.0,
                     "m23471" = f.23471.0.0,
                     "m23466" = f.23466.0.0,
                     "m23449" = f.23449.0.0,
                     "m23456" = f.23456.0.0,
                     "m23447" = f.23447.0.0,
                     "m23454" = f.23454.0.0,
                     "m23444" = f.23444.0.0,
                     "m23451" = f.23451.0.0,
                     "m23445" = f.23445.0.0,
                     "m23459" = f.23459.0.0,
                     "m23452" = f.23452.0.0,
                     "m23468" = f.23468.0.0,
                     "m23437" = f.23437.0.0,
                     "m23434" = f.23434.0.0,
                     "m23483" = f.23483.0.0,
                     "m23414" = f.23414.0.0,
                     "m23525" = f.23525.0.0,
                     "m23413" = f.23413.0.0,
                     "m23560" = f.23560.0.0,
                     "m23532" = f.23532.0.0,
                     "m23497" = f.23497.0.0,
                     "m23567" = f.23567.0.0,
                     "m23539" = f.23539.0.0,
                     "m23504" = f.23504.0.0,
                     "m23574" = f.23574.0.0,
                     "m23546" = f.23546.0.0,
                     "m23511" = f.23511.0.0,
                     "m23412" = f.23412.0.0,
                     "m23553" = f.23553.0.0,
                     "m23490" = f.23490.0.0,
                     "m23518" = f.23518.0.0,
                     "m23579" = f.23579.0.0,
                     "m23609" = f.23609.0.0,
                     "m23634" = f.23634.0.0,
                     "m23614" = f.23614.0.0,
                     "m23589" = f.23589.0.0,
                     "m23639" = f.23639.0.0,
                     "m23619" = f.23619.0.0,
                     "m23594" = f.23594.0.0,
                     "m23644" = f.23644.0.0,
                     "m23624" = f.23624.0.0,
                     "m23599" = f.23599.0.0,
                     "m23629" = f.23629.0.0,
                     "m23584" = f.23584.0.0,
                     "m23604" = f.23604.0.0,
                     "m23446" = f.23446.0.0,
                     "m23458" = f.23458.0.0,
                     "m23453" = f.23453.0.0,
                     "m23472" = f.23472.0.0,
                     "m23402" = f.23402.0.0,
                     "m23448" = f.23448.0.0,
                     "m23455" = f.23455.0.0,
                     "m23438" = f.23438.0.0,
                     "m23400" = f.23400.0.0,
                     "m23401" = f.23401.0.0,
                     "m23436" = f.23436.0.0,
                     "m23464" = f.23464.0.0,
                     "m23427" = f.23427.0.0,
                     "m23415" = f.23415.0.0,
                     "m23442" = f.23442.0.0,
                     "m23419" = f.23419.0.0,
                     "m23482" = f.23482.0.0,
                     "m23426" = f.23426.0.0,
                     "m23524" = f.23524.0.0,
                     "m23425" = f.23425.0.0,
                     "m23559" = f.23559.0.0,
                     "m23531" = f.23531.0.0,
                     "m23496" = f.23496.0.0,
                     "m23423" = f.23423.0.0,
                     "m23566" = f.23566.0.0,
                     "m23538" = f.23538.0.0,
                     "m23503" = f.23503.0.0,
                     "m23573" = f.23573.0.0,
                     "m23545" = f.23545.0.0,
                     "m23510" = f.23510.0.0,
                     "m23424" = f.23424.0.0,
                     "m23552" = f.23552.0.0,
                     "m23489" = f.23489.0.0,
                     "m23517" = f.23517.0.0,
                     "m23411" = f.23411.0.0,
                     "m23407" = f.23407.0.0,
                     "m23487" = f.23487.0.0,
                     "m23410" = f.23410.0.0,
                     "m23529" = f.23529.0.0,
                     "m23409" = f.23409.0.0,
                     "m23564" = f.23564.0.0,
                     "m23536" = f.23536.0.0,
                     "m23501" = f.23501.0.0,
                     "m23571" = f.23571.0.0,
                     "m23543" = f.23543.0.0,
                     "m23508" = f.23508.0.0,
                     "m23578" = f.23578.0.0,
                     "m23550" = f.23550.0.0,
                     "m23515" = f.23515.0.0,
                     "m23408" = f.23408.0.0,
                     "m23557" = f.23557.0.0,
                     "m23494" = f.23494.0.0,
                     "m23522" = f.23522.0.0,
                     "m23435" = f.23435.0.0,
                     "m23583" = f.23583.0.0,
                     "m23613" = f.23613.0.0,
                     "m23638" = f.23638.0.0,
                     "m23618" = f.23618.0.0,
                     "m23593" = f.23593.0.0,
                     "m23643" = f.23643.0.0,
                     "m23623" = f.23623.0.0,
                     "m23598" = f.23598.0.0,
                     "m23648" = f.23648.0.0,
                     "m23628" = f.23628.0.0,
                     "m23603" = f.23603.0.0,
                     "m23633" = f.23633.0.0,
                     "m23588" = f.23588.0.0,
                     "m23608" = f.23608.0.0,
                     "m23469" = f.23469.0.0,
                     "m23403" = f.23403.0.0,
                     "m23467" = f.23467.0.0)

nmr <- NMR[,c(                     "m23474" ,
                                   "m23475" ,
                                   "m23476" ,
                                   "m23477" ,
                                   "m23460" ,
                                   "m23479" ,
                                   "m23440" ,
                                   "m23439" ,
                                   "m23441" ,
                                   "m23433" ,
                                   "m23432" ,
                                   "m23431" ,
                                   "m23484" ,
                                   "m23526" ,
                                   "m23561" ,
                                   "m23533" ,
                                   "m23498" ,
                                   "m23568" ,
                                   "m23540" ,
                                   "m23505" ,
                                   "m23575" ,
                                   "m23547" ,
                                   "m23512" ,
                                   "m23554" ,
                                   "m23491" ,
                                   "m23519" ,
                                   "m23580" ,
                                   "m23610" ,
                                   "m23635" ,
                                   "m23615" ,
                                   "m23590" ,
                                   "m23640" ,
                                   "m23620" ,
                                   "m23595" ,
                                   "m23645" ,
                                   "m23625" ,
                                   "m23600" ,
                                   "m23630" ,
                                   "m23585" ,
                                   "m23605" ,
                                   "m23485" ,
                                   "m23418" ,
                                   "m23527" ,
                                   "m23417" ,
                                   "m23562" ,
                                   "m23534" ,
                                   "m23499" ,
                                   "m23569" ,
                                   "m23541" ,
                                   "m23506" ,
                                   "m23576" ,
                                   "m23548" ,
                                   "m23513" ,
                                   "m23416" ,
                                   "m23555" ,
                                   "m23492" ,
                                   "m23520" ,
                                   "m23581" ,
                                   "m23611" ,
                                   "m23636" ,
                                   "m23616" ,
                                   "m23591" ,
                                   "m23641" ,
                                   "m23621" ,
                                   "m23596" ,
                                   "m23646" ,
                                   "m23626" ,
                                   "m23601" ,
                                   "m23631" ,
                                   "m23586" ,
                                   "m23606" ,
                                   "m23473" ,
                                   "m23404" ,
                                   "m23481" ,
                                   "m23430" ,
                                   "m23523" ,
                                   "m23429" ,
                                   "m23558" ,
                                   "m23530" ,
                                   "m23495" ,
                                   "m23565" ,
                                   "m23537" ,
                                   "m23502" ,
                                   "m23572" ,
                                   "m23544" ,
                                   "m23509" ,
                                   "m23428" ,
                                   "m23551" ,
                                   "m23488" ,
                                   "m23516" ,
                                   "m23478" ,
                                   "m23443" ,
                                   "m23450" ,
                                   "m23457" ,
                                   "m23486" ,
                                   "m23422" ,
                                   "m23528" ,
                                   "m23421" ,
                                   "m23563" ,
                                   "m23535" ,
                                   "m23500" ,
                                   "m23570" ,
                                   "m23542" ,
                                   "m23507" ,
                                   "m23577" ,
                                   "m23549" ,
                                   "m23514" ,
                                   "m23420" ,
                                   "m23556" ,
                                   "m23493" ,
                                   "m23521" ,
                                   "m23582" ,
                                   "m23612" ,
                                   "m23637" ,
                                   "m23617" ,
                                   "m23592" ,
                                   "m23642" ,
                                   "m23622" ,
                                   "m23597" ,
                                   "m23647" ,
                                   "m23627" ,
                                   "m23602" ,
                                   "m23632" ,
                                   "m23587" ,
                                   "m23607" ,
                                   "m23470" ,
                                   "m23461" ,
                                   "m23462" ,
                                   "m23480" ,
                                   "m23406" ,
                                   "m23463" ,
                                   "m23465" ,
                                   "m23405" ,
                                   "m23471" ,
                                   "m23466" ,
                                   "m23449" ,
                                   "m23456" ,
                                   "m23447" ,
                                   "m23454" ,
                                   "m23444" ,
                                   "m23451" ,
                                   "m23445" ,
                                   "m23459" ,
                                   "m23452" ,
                                   "m23468" ,
                                   "m23437" ,
                                   "m23434" ,
                                   "m23483" ,
                                   "m23414" ,
                                   "m23525" ,
                                   "m23413" ,
                                   "m23560" ,
                                   "m23532" ,
                                   "m23497" ,
                                   "m23567" ,
                                   "m23539" ,
                                   "m23504" ,
                                   "m23574" ,
                                   "m23546" ,
                                   "m23511" ,
                                   "m23412" ,
                                   "m23553" ,
                                   "m23490" ,
                                   "m23518" ,
                                   "m23579" ,
                                   "m23609" ,
                                   "m23634" ,
                                   "m23614" ,
                                   "m23589" ,
                                   "m23639" ,
                                   "m23619" ,
                                   "m23594" ,
                                   "m23644" ,
                                   "m23624" ,
                                   "m23599" ,
                                   "m23629" ,
                                   "m23584" ,
                                   "m23604" ,
                                   "m23446" ,
                                   "m23458" ,
                                   "m23453" ,
                                   "m23472" ,
                                   "m23402" ,
                                   "m23448" ,
                                   "m23455" ,
                                   "m23438" ,
                                   "m23400" ,
                                   "m23401" ,
                                   "m23436" ,
                                   "m23464" ,
                                   "m23427" ,
                                   "m23415" ,
                                   "m23442" ,
                                   "m23419" ,
                                   "m23482" ,
                                   "m23426" ,
                                   "m23524" ,
                                   "m23425" ,
                                   "m23559" ,
                                   "m23531" ,
                                   "m23496" ,
                                   "m23423" ,
                                   "m23566" ,
                                   "m23538" ,
                                   "m23503" ,
                                   "m23573" ,
                                   "m23545" ,
                                   "m23510" ,
                                   "m23424" ,
                                   "m23552" ,
                                   "m23489" ,
                                   "m23517" ,
                                   "m23411" ,
                                   "m23407" ,
                                   "m23487" ,
                                   "m23410" ,
                                   "m23529" ,
                                   "m23409" ,
                                   "m23564" ,
                                   "m23536" ,
                                   "m23501" ,
                                   "m23571" ,
                                   "m23543" ,
                                   "m23508" ,
                                   "m23578" ,
                                   "m23550" ,
                                   "m23515" ,
                                   "m23408" ,
                                   "m23557" ,
                                   "m23494" ,
                                   "m23522" ,
                                   "m23435" ,
                                   "m23583" ,
                                   "m23613" ,
                                   "m23638" ,
                                   "m23618" ,
                                   "m23593" ,
                                   "m23643" ,
                                   "m23623" ,
                                   "m23598" ,
                                   "m23648" ,
                                   "m23628" ,
                                   "m23603" ,
                                   "m23633" ,
                                   "m23588" ,
                                   "m23608" ,
                                   "m23469" ,
                                   "m23403" ,
                                   "m23467" ,
                                   "ID")]

NMR_AR <- merge(data_nona,nmr,by = "ID",all.x = T)
summary(NMR_AR)
NMR_AR$First_dis <- NULL
NMR_AR$time <- NULL
NMR_AR$Date_Death <- NULL
NMR_AR_nona <- na.omit(NMR_AR)#除去188373，剩186299

table(NMR_AR_nona$AR_Outcome)
#0      1 
#184921   1378

table(NMR_AR_nona$AR_Outcome,NMR_AR_nona$Sleep_Pattern)
#healthy intermediate   poor
#0  107168        73227   4526
#1     737          595     46

saveRDS(NMR_AR_nona,file = "NMR_AR_nona.rds")
NMR_AR_nona <- readRDS("NMR_AR_nona.rds")

##归一化####
# 使用scale()函数
biomarkers <- c(
  "m23474" ,
  "m23475" ,
  "m23476" ,
  "m23477" ,
  "m23460" ,
  "m23479" ,
  "m23440" ,
  "m23439" ,
  "m23441" ,
  "m23433" ,
  "m23432" ,
  "m23431" ,
  "m23484" ,
  "m23526" ,
  "m23561" ,
  "m23533" ,
  "m23498" ,
  "m23568" ,
  "m23540" ,
  "m23505" ,
  "m23575" ,
  "m23547" ,
  "m23512" ,
  "m23554" ,
  "m23491" ,
  "m23519" ,
  "m23580" ,
  "m23610" ,
  "m23635" ,
  "m23615" ,
  "m23590" ,
  "m23640" ,
  "m23620" ,
  "m23595" ,
  "m23645" ,
  "m23625" ,
  "m23600" ,
  "m23630" ,
  "m23585" ,
  "m23605" ,
  "m23485" ,
  "m23418" ,
  "m23527" ,
  "m23417" ,
  "m23562" ,
  "m23534" ,
  "m23499" ,
  "m23569" ,
  "m23541" ,
  "m23506" ,
  "m23576" ,
  "m23548" ,
  "m23513" ,
  "m23416" ,
  "m23555" ,
  "m23492" ,
  "m23520" ,
  "m23581" ,
  "m23611" ,
  "m23636" ,
  "m23616" ,
  "m23591" ,
  "m23641" ,
  "m23621" ,
  "m23596" ,
  "m23646" ,
  "m23626" ,
  "m23601" ,
  "m23631" ,
  "m23586" ,
  "m23606" ,
  "m23473" ,
  "m23404" ,
  "m23481" ,
  "m23430" ,
  "m23523" ,
  "m23429" ,
  "m23558" ,
  "m23530" ,
  "m23495" ,
  "m23565" ,
  "m23537" ,
  "m23502" ,
  "m23572" ,
  "m23544" ,
  "m23509" ,
  "m23428" ,
  "m23551" ,
  "m23488" ,
  "m23516" ,
  "m23478" ,
  "m23443" ,
  "m23450" ,
  "m23457" ,
  "m23486" ,
  "m23422" ,
  "m23528" ,
  "m23421" ,
  "m23563" ,
  "m23535" ,
  "m23500" ,
  "m23570" ,
  "m23542" ,
  "m23507" ,
  "m23577" ,
  "m23549" ,
  "m23514" ,
  "m23420" ,
  "m23556" ,
  "m23493" ,
  "m23521" ,
  "m23582" ,
  "m23612" ,
  "m23637" ,
  "m23617" ,
  "m23592" ,
  "m23642" ,
  "m23622" ,
  "m23597" ,
  "m23647" ,
  "m23627" ,
  "m23602" ,
  "m23632" ,
  "m23587" ,
  "m23607" ,
  "m23470" ,
  "m23461" ,
  "m23462" ,
  "m23480" ,
  "m23406" ,
  "m23463" ,
  "m23465" ,
  "m23405" ,
  "m23471" ,
  "m23466" ,
  "m23449" ,
  "m23456" ,
  "m23447" ,
  "m23454" ,
  "m23444" ,
  "m23451" ,
  "m23445" ,
  "m23459" ,
  "m23452" ,
  "m23468" ,
  "m23437" ,
  "m23434" ,
  "m23483" ,
  "m23414" ,
  "m23525" ,
  "m23413" ,
  "m23560" ,
  "m23532" ,
  "m23497" ,
  "m23567" ,
  "m23539" ,
  "m23504" ,
  "m23574" ,
  "m23546" ,
  "m23511" ,
  "m23412" ,
  "m23553" ,
  "m23490" ,
  "m23518" ,
  "m23579" ,
  "m23609" ,
  "m23634" ,
  "m23614" ,
  "m23589" ,
  "m23639" ,
  "m23619" ,
  "m23594" ,
  "m23644" ,
  "m23624" ,
  "m23599" ,
  "m23629" ,
  "m23584" ,
  "m23604" ,
  "m23446" ,
  "m23458" ,
  "m23453" ,
  "m23472" ,
  "m23402" ,
  "m23448" ,
  "m23455" ,
  "m23438" ,
  "m23400" ,
  "m23401" ,
  "m23436" ,
  "m23464" ,
  "m23427" ,
  "m23415" ,
  "m23442" ,
  "m23419" ,
  "m23482" ,
  "m23426" ,
  "m23524" ,
  "m23425" ,
  "m23559" ,
  "m23531" ,
  "m23496" ,
  "m23423" ,
  "m23566" ,
  "m23538" ,
  "m23503" ,
  "m23573" ,
  "m23545" ,
  "m23510" ,
  "m23424" ,
  "m23552" ,
  "m23489" ,
  "m23517" ,
  "m23411" ,
  "m23407" ,
  "m23487" ,
  "m23410" ,
  "m23529" ,
  "m23409" ,
  "m23564" ,
  "m23536" ,
  "m23501" ,
  "m23571" ,
  "m23543" ,
  "m23508" ,
  "m23578" ,
  "m23550" ,
  "m23515" ,
  "m23408" ,
  "m23557" ,
  "m23494" ,
  "m23522" ,
  "m23435" ,
  "m23583" ,
  "m23613" ,
  "m23638" ,
  "m23618" ,
  "m23593" ,
  "m23643" ,
  "m23623" ,
  "m23598" ,
  "m23648" ,
  "m23628" ,
  "m23603" ,
  "m23633" ,
  "m23588" ,
  "m23608" ,
  "m23469" ,
  "m23403" ,
  "m23467" 
)

NMR_AR_nona_z <- NMR_AR_nona %>%
  mutate(across(all_of(biomarkers), ~ scale(.x)[, 1]))

#筛选####
library(tidyverse)
library(mediation)
library(survival)
library(furrr)
library(broom)
library(ggrepel)
library(future)
library(purrr)

# 设置并行计算
plan(multisession, workers = parallel::detectCores() - 1)

# 定义协变量
covariates_formula <- "Sex + Age + Ethnicity + alcohol + bmi + smoke + TDI + Education_lev + asthma + allergy + eczema"

metab_names <- biomarkers

## 筛选有意义的生物指标
# 函数：筛选与睡眠模式显著相关的代谢物（包含95%置信区间）
filter_sleep_associated_metabs <- function(metab_name) {
  formula <- as.formula(paste(metab_name, "~ Sleep_Pattern2 +", covariates_formula))
  model <- lm(formula, data = NMR_AR_nona_z)
  
  # 获取包含置信区间的模型结果
  result <- broom::tidy(model, conf.int = TRUE) %>%  # 添加conf.int参数
    dplyr::filter(term == "Sleep_Pattern2") %>%
    dplyr::select(estimate, conf.low, conf.high, p.value) %>%  # 添加置信区间列
    dplyr::rename(
      beta_sleep = estimate,
      ci_low_sleep = conf.low,      # 置信区间下限
      ci_high_sleep = conf.high,     # 置信区间上限
      p_sleep = p.value
    ) %>%
    dplyr::mutate(metab_name = metab_name)
  
  return(result)
}

# 函数：筛选与AR显著相关的代谢物（使用Cox回归，包含HR的95%置信区间）
filter_ar_associated_metabs <- function(metab_name) {
  formula <- as.formula(paste("Surv(Time_Event_AR, AR_Outcome == 1) ~", metab_name, "+ Sleep_Pattern2 +", covariates_formula))
  model <- survival::coxph(formula, data = NMR_AR_nona_z)
  
  # 获取包含置信区间的模型结果（指数化后得到HR）
  result <- broom::tidy(model, exponentiate = TRUE, conf.int = TRUE) %>%  # 添加参数
    dplyr::filter(term == metab_name) %>%
    dplyr::select(estimate, conf.low, conf.high, p.value) %>%
    dplyr::rename(
      hr_ar = estimate,       # 风险比
      hr_ci_low_ar = conf.low,   # HR置信区间下限
      hr_ci_high_ar = conf.high, # HR置信区间上限
      p_ar = p.value
    ) %>%
    dplyr::mutate(
      log_hr = log(hr_ar),    # 计算对数风险比
      metab_name = metab_name
    ) %>%
    dplyr::select(metab_name, log_hr, hr_ar, hr_ci_low_ar, hr_ci_high_ar, p_ar)
  
  return(result)
}

# 并行筛选
sleep_metab_results <- future_map_dfr(metab_names, filter_sleep_associated_metabs, .progress = TRUE)
ar_metab_results <- future_map_dfr(metab_names, filter_ar_associated_metabs, .progress = TRUE)

# 合并结果并筛选
candidate_metabs <- sleep_metab_results %>%
  inner_join(ar_metab_results, by = "metab_name") %>%
  filter(p_sleep < 0.05, p_ar < 0.05) %>%
  mutate(
    # 计算中介效应量
    mediation_effect = beta_sleep * log_hr,
    
    # 判断效应方向一致性
    direction = ifelse(beta_sleep * log_hr > 0, "Consistent", "Inconsistent"),
    
    # 效应大小（绝对值）
    effect_size = abs(mediation_effect)
  ) %>%
  arrange(desc(effect_size))

# 保存筛选结果
write.csv(candidate_metabs, "candidate_metabolites_NMR.csv", row.names = FALSE)
candidate_metabs <- read.csv(file = "candidate_metabolites_NMR.csv")

# 可视化筛选结果
p <- ggplot(candidate_metabs, aes(x = beta_sleep, y = hr_ar, color = direction)) +
  geom_point(alpha = 0.7) +
  geom_hline(yintercept = 1, linetype = "dashed") + # HR=1 表示无效应
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_text_repel(aes(label = metab_name), size = 4, max.overlaps = 50) +
  scale_color_manual(values = c("Consistent" = "#E41A1C", "Inconsistent" = "#377EB8")) +
  scale_y_log10() +  # 对数坐标轴更易展示HR
  labs(x = "Sleep Pattern - Metabolite (β)",
       y = "Metabolite - AR (HR)",
       color = "Direction") +
  theme_minimal(base_size = 16) +   # 关键一行
  theme(legend.position = "bottom")
p

consistent_metabs <- candidate_metabs[candidate_metabs$direction == "Consistent", ]

metab_names <- consistent_metabs$metab_name
print(metab_names)
# "m23572" "m23624" "m23575" "m23541" "m23538" "m23539" "m23576" "m23540" "m23547" "m23417"
# "m23425" "m23413" "m23405" "m23531" "m23534" "m23532" "m23471" "m23542" "m23533" "m23404"

# 创建代谢物名称映射
metab_name_mapping <- c(
  "m23540" = "Cholesterol in Medium LDL",
  "m23575" = "Cholesterol in Small HDL",
  "m23576" = "Cholesteryl Esters in Small HDL",
  "m23572" = "Concentration of Small HDL Particles",
  "m23542" = "Free Cholesterol in Medium LDL",
  "m23405" = "LDL Cholesterol",
  "m23471" = "Lactate",
  "m23532" = "Phospholipids in Large LDL",
  "m23539" = "Phospholipids in Medium LDL",
  "m23425" = "Total Lipids in LDL",
  "m23538" = "Total Lipids in Medium LDL",
  "m23533" = "Cholesterol in Large LDL",
  "m23547" = "Cholesterol in Small LDL",
  "m23417" = "Cholesteryl Esters in LDL",
  "m23534" = "Cholesteryl Esters in Large LDL",
  "m23541" = "Cholesteryl Esters in Medium LDL",
  "m23404" = "Clinical LDL Cholesterol",
  "m23413" = "Phospholipids in LDL",
  "m23624" = "Phospholipids to Total Lipids in Small LDL percentage",
  "m23531" = "Total Lipids in Large LDL"
)

# 应用名称映射到数据框
consistent_metabs2 <- consistent_metabs %>%
  mutate(metab_name = ifelse(metab_name %in% names(metab_name_mapping), 
                             metab_name_mapping[metab_name], 
                             metab_name))

consistent_metabs3 <- consistent_metabs2 %>%
  # 将所有数值列保留3位小数
  mutate(
    across(c(beta_sleep, ci_low_sleep,ci_high_sleep,p_sleep,log_hr,hr_ar,hr_ci_low_ar,hr_ci_high_ar,p_ar), 
           ~ round(., 3))
  )

write.csv(consistent_metabs3, "consistent_metabs.csv", row.names = FALSE)

#中介分析新####
library(survival)
library(CMAverse)

# 转换时间变量为数值型
NMR_AR_nona_z$Time_Event_AR <- as.numeric(NMR_AR_nona_z$Time_Event_AR)

# 定义要分析的代谢物列表
metabolites <- c("m23540", "m23575", "m23576", "m23572", "m23542", 
                 "m23405", "m23471", "m23532", "m23539", "m23425", 
                 "m23538", "m23533", "m23547", "m23417", "m23534", 
                 "m23541", "m23404", "m23413", "m23624", "m23531")

# 创建空列表存储所有结果
all_results <- list()

# 循环分析每个代谢物
for (metabolite in metabolites) {
  cat("正在分析代谢物:", metabolite, "\n")
  set.seed(123)
  tryCatch({
    # 创建 Cox 模型
    cox_formula <- as.formula(paste("Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern2 +", 
                                    metabolite, "+ Sex + Age + Ethnicity + alcohol + bmi + smoke + TDI + Education_lev + asthma + allergy + eczema"))
    
    cox_model <- coxph(cox_formula, data = NMR_AR_nona_z)
    
    # 运行中介分析
    exp_temp <- cmest(data = NMR_AR_nona_z, model = "rb", 
                      outcome = "Time_Event_AR", event = "AR_Outcome",
                      exposure = "Sleep_Pattern2", mediator = metabolite, 
                      basec = c("Sex", "Age", "Ethnicity", "alcohol", "bmi", 
                                "smoke", "TDI", "Education_lev", "asthma", 
                                "allergy", "eczema"), 
                      EMint = FALSE, mreg = list("linear"), yreg = cox_model, 
                      astar = 1, a = 2, mval = list(0), 
                      estimation = "imputation", 
                      inference = "bootstrap", nboot = 500)
    
    # 创建效应数据框
    effects_df <- data.frame(
      Effect = names(exp_temp$effect.pe),
      Estimate = unlist(exp_temp$effect.pe),
      Std.Error = unlist(exp_temp$effect.se),
      CI_Lower = unlist(exp_temp$effect.ci.low),
      CI_Upper = unlist(exp_temp$effect.ci.high),
      P_Value = unlist(exp_temp$effect.pval),
      Metabolite = metabolite  # 添加代谢物标识
    )
    
    # 存储到列表
    all_results[[metabolite]] <- list(
      cmest_object = exp_temp,
      effects_df = effects_df
    )
    
    cat("完成代谢物:", metabolite, "\n\n")
    
  }, error = function(e) {
    cat("分析代谢物", metabolite, "时出错:", e$message, "\n\n")
  })
}

summary(all_results$m23540$cmest_object)
#Estimate Std.error   95% CIL 95% CIU  P.val    
#Rcde  1.1749673 0.0553805 1.0669773   1.279 <2e-16 ***
#  Rpnde 1.1749673 0.0553805 1.0669773   1.279 <2e-16 ***
#  Rtnde 1.1749673 0.0553805 1.0669773   1.279 <2e-16 ***
#  Rpnie 1.0018118 0.0008668 1.0001154   1.003   0.04 *  
#  Rtnie 1.0018118 0.0008668 1.0001154   1.003   0.04 *  
#  Rte   1.1770960 0.0554798 1.0699057   1.282 <2e-16 ***
#  pm    0.0120204 0.0089542 0.0006963   0.034   0.04 * 


# 保存每个代谢物的单独结果
for (metabolite in metabolites) {
  if (!is.null(all_results[[metabolite]])) {
    filename <- paste0("effects_", metabolite, ".csv")
    write.csv(all_results[[metabolite]]$effects_df, filename, row.names = FALSE)
  }
}


# 提取所有代谢物的中介比例信息
pm_summary <- data.frame()

for (metabolite in metabolites) {
  if (!is.null(all_results[[metabolite]])) {
    effects_df <- all_results[[metabolite]]$effects_df
    
    # 提取中介比例行
    pm_row <- effects_df[effects_df$Effect == "pm", ]
    
    if (nrow(pm_row) > 0) {
      pm_summary <- rbind(pm_summary, pm_row)
    }
  }
}

# 重新排列列，使代谢物名称在第一列
pm_summary <- pm_summary[, c("Metabolite", "Effect", "Estimate", "Std.Error", 
                             "CI_Lower", "CI_Upper", "P_Value")]

# 显示汇总结果
print(pm_summary)


# 创建包含所有效应的汇总表格
all_effects_summary <- data.frame()

for (metabolite in metabolites) {
  if (!is.null(all_results[[metabolite]])) {
    effects_df <- all_results[[metabolite]]$effects_df
    all_effects_summary <- rbind(all_effects_summary, effects_df)
  }
}

# 重新排列列
all_effects_summary <- all_effects_summary[, c("Metabolite", "Effect", "Estimate", 
                                               "Std.Error", "CI_Lower", "CI_Upper", "P_Value")]

# 显示前几行
head(all_effects_summary)


# 创建用于发表的格式化表格
publication_table <- pm_summary

# 添加百分比形式的中介比例
publication_table$Proportion_Mediated_Percent <- round(publication_table$Estimate * 100, 2)
publication_table$CI_Percent <- paste0("[", 
                                       round(publication_table$CI_Lower * 100, 2), 
                                       ", ", 
                                       round(publication_table$CI_Upper * 100, 2), 
                                       "]")

# 添加显著性标记
publication_table$Significance <- ifelse(publication_table$P_Value < 0.001, "***",
                                         ifelse(publication_table$P_Value < 0.01, "**",
                                                ifelse(publication_table$P_Value < 0.05, "*", "")))

# 选择需要的列
final_table <- publication_table[, c("Metabolite", "Proportion_Mediated_Percent", 
                                     "CI_Percent", "P_Value", "Significance")]

# 重命名列
colnames(final_table) <- c("Metabolite", "Proportion Mediated (%)", 
                           "95% CI (%)", "P Value", "Significance")

# 显示最终表格
print(final_table)

# 保存汇总结果到CSV文件
write.csv(pm_summary, "mediation_proportion_summary.csv", row.names = FALSE)
write.csv(all_effects_summary, "all_effects_summary.csv", row.names = FALSE)
write.csv(final_table, "publication_ready_table.csv", row.names = FALSE)

cat("所有结果已保存到CSV文件\n")

# 创建代谢物名称映射
metab_name_mapping <- c(
  "m23540" = "Cholesterol in Medium LDL",
  "m23575" = "Cholesterol in Small HDL",
  "m23576" = "Cholesteryl Esters in Small HDL",
  "m23572" = "Concentration of Small HDL Particles",
  "m23542" = "Free Cholesterol in Medium LDL",
  "m23405" = "LDL Cholesterol",
  "m23471" = "Lactate",
  "m23532" = "Phospholipids in Large LDL",
  "m23539" = "Phospholipids in Medium LDL",
  "m23425" = "Total Lipids in LDL",
  "m23538" = "Total Lipids in Medium LDL",
  "m23533" = "Cholesterol in Large LDL",
  "m23547" = "Cholesterol in Small LDL",
  "m23417" = "Cholesteryl Esters in LDL",
  "m23534" = "Cholesteryl Esters in Large LDL",
  "m23541" = "Cholesteryl Esters in Medium LDL",
  "m23404" = "Clinical LDL Cholesterol",
  "m23413" = "Phospholipids in LDL",
  "m23624" = "Phospholipids to Total Lipids in Small LDL percentage",
  "m23531" = "Total Lipids in Large LDL"
)

# 应用名称映射到数据框
final_table2 <- final_table %>%
  mutate(Metabolite = ifelse(Metabolite %in% names(metab_name_mapping), 
                             metab_name_mapping[Metabolite], 
                             Metabolite))
write.csv(final_table2, "publication_ready_table2.csv", row.names = FALSE)

final_table3 <- merge(consistent_metabs3,final_table2,by.x = "metab_name",by.y = "Metabolite")
final_table3 <- final_table3 %>% arrange(desc(abs(`Proportion Mediated (%)`)))
write.csv(final_table3, "publication_ready_table3.csv", row.names = FALSE)

pm_summary2 <- pm_summary %>%
  mutate(Metabolite = ifelse(Metabolite %in% names(metab_name_mapping), 
                             metab_name_mapping[Metabolite], 
                             Metabolite))

library(dplyr)
#筛选阳性结果
pm_summary3 <- pm_summary2 %>%
  filter(P_Value < 0.05) %>%
  arrange(desc(abs(Estimate)))

# 添加百分比形式的中介比例
pm_summary3$PM_Percent <- pm_summary3$Estimate * 100
pm_summary3$CI_Lower_Percent <- pm_summary3$CI_Lower * 100
pm_summary3$CI_Upper_Percent <- pm_summary3$CI_Upper * 100

p1 <- ggplot(pm_summary3, aes(x = reorder(Metabolite, PM_Percent), y = PM_Percent)) +
  geom_point(aes(color = PM_Percent),size = 2.5) + 
  geom_errorbar(aes(ymin = CI_Lower_Percent, ymax = CI_Upper_Percent, color = PM_Percent), 
                width = 0.15, linewidth = 1) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
  coord_flip() +
  # 颜色梯度设置
  scale_color_gradient(
    low = "blue", 
    high = "red", 
    name = "PM",
    # 显示两位小数
    labels = function(x) {
      
      # 显示两位小数
      ifelse(
        x == 0, "0.00%",
        paste0(formatC(x, format = "f", digits = 2), "%")
      )
    }
  ) +
  labs(x = "Metabolite",
       y = "PM(%)") +
  theme_minimal(base_size = 14) +
  theme(axis.text.y = element_text(size = 10)) 

p1

#####敏感性分析####
####夜班###
data_nona <- readRDS(file = "data_nona_night.rds")
# 基于百分位数（如低于1%或高于99%）
lower_perc <- quantile(data_nona$bmi, 0.01, na.rm = TRUE)
upper_perc <- quantile(data_nona$bmi, 0.99, na.rm = TRUE)
outliers_perc <- which(data_nona$bmi < lower_perc | data_nona$bmi > upper_perc)

# 定义缩尾函数
winsorize <- function(x, probs = c(0.01, 0.99)) {
  lower <- quantile(x, probs[1], na.rm = TRUE)
  upper <- quantile(x, probs[2], na.rm = TRUE)
  x[x < lower] <- lower
  x[x > upper] <- upper
  return(x)
}

# 应用：对BMI进行1%和99%的缩尾处理
data_nona$bmi_wins <- winsorize(data_nona$bmi, probs = c(0.01, 0.99))

# 检查处理后的效果
summary(data_nona$bmi_wins) # 可以看到最大值和最小值被“拉回”了

saveRDS(data_nona, "data_nona_night_bmi.rds")

##模型3(加入协变量的复杂模型)
fit_AR_3 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ night + Sex + Age + Ethnicity + alcohol + bmi_wins + smoke + TDI + Education_lev + asthma + allergy + eczema, data = data_nona)
summary(fit_AR_3)
AR_cox_3 <- tbl_regression(fit_AR_3, exponentiate = TRUE)
AR_cox_3
#输出cox结果
AR_cox_3 %>%
  as_gt() %>%
  gt::gtsave(filename = "AR_cox_3_night_bmi.html")

####睡眠模式###
data_nona <- readRDS(file = "data_nona_sleep.rds")
# 基于百分位数（如低于1%或高于99%）
lower_perc <- quantile(data_nona$bmi, 0.01, na.rm = TRUE)
upper_perc <- quantile(data_nona$bmi, 0.99, na.rm = TRUE)
outliers_perc <- which(data_nona$bmi < lower_perc | data_nona$bmi > upper_perc)

# 定义缩尾函数
winsorize <- function(x, probs = c(0.01, 0.99)) {
  lower <- quantile(x, probs[1], na.rm = TRUE)
  upper <- quantile(x, probs[2], na.rm = TRUE)
  x[x < lower] <- lower
  x[x > upper] <- upper
  return(x)
}

# 应用：对BMI进行1%和99%的缩尾处理
data_nona$bmi_wins <- winsorize(data_nona$bmi, probs = c(0.01, 0.99))

# 检查处理后的效果
summary(data_nona$bmi_wins) # 可以看到最大值和最小值被“拉回”了

saveRDS(data_nona, "data_nona_sleep_bmi.rds")

##模型3(加入协变量的复杂模型)
fit_AR_3 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern + Sex + Age + Ethnicity + alcohol + bmi_wins + smoke + TDI + Education_lev + asthma + allergy + eczema, data = data_nona)
summary(fit_AR_3)
AR_cox_3 <- tbl_regression(fit_AR_3, exponentiate = TRUE)
AR_cox_3
#输出cox结果
AR_cox_3 %>%
  as_gt() %>%
  gt::gtsave(filename = "AR_cox_3_sleep_bmi.html")

#3分类趋势（每减1级）####
data_nona$Sleep_Pattern2 <- ifelse(data_nona$Sleep_Pattern == "healthy",1,
                                   ifelse(data_nona$Sleep_Pattern == "intermediate",2,3))

fit_AR_3 <- coxph(Surv(Time_Event_AR, AR_Outcome == 1) ~ Sleep_Pattern2 + Sex + Age + Ethnicity + alcohol + bmi_wins + smoke + TDI + Education_lev + asthma + allergy + eczema, data = data_nona)
summary(fit_AR_3)
AR_cox_3 <- tbl_regression(fit_AR_3, exponentiate = TRUE)
AR_cox_3
#输出cox结果
AR_cox_3 %>%
  as_gt() %>%
  gt::gtsave(filename = "AR_cox_3_sleeptrend_bmi.html")
