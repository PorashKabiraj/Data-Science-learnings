# Step 1: Load the dataset
df_nmes<-read.csv("NMES1988.csv",sep=",")
head(df_nmes)
str(df_nmes)
dim(df_nmes)
df_nmes$rownames<-NULL
summary(df_nmes)
colSums(is.na(df_nmes))

# Create the modified dataset (missing values, noise values and invalid values are added)
# Step 2 part: delete some values to create missing values
df_nmes$income[seq(5,4406,40)]<-NA
df_nmes$school[seq(7,4406,60)]<-NA
df_nmes$health[seq(11,4406,70)]<-NA
df_nmes$region[seq(13,4406,90)]<-NA
# Step 3 part: add noise values (categorical and numerical)
df_nmes$gender[seq(3,4406,150)]<-"femle"
df_nmes$gender[seq(8,4406,250)]<-"mle"
df_nmes$married[seq(4,4406,200)]<-"yess"
df_nmes$age[seq(9,4406,120)]<-df_nmes$age[seq(9,4406,120)]*10
df_nmes$hospital[seq(15,4406,300)]<-45
# Step 4 part: add invalid values (negative counts)
df_nmes$visits[seq(20,4406,400)]<-(-3)
df_nmes$chronic[seq(25,4406,500)]<-(-1)
df_nmes$emergency[seq(30,4406,600)]<-(-2)
# save the updated dataset
write.csv(df_nmes,"NMES1988_updated.csv",row.names=FALSE)

# Step 2: Missing value handling
colSums(is.na(df_nmes))
print(sum(is.na(df_nmes)))
# i. Discard instances
df_discard<-na.omit(df_nmes)
print(nrow(df_nmes))
print(nrow(df_discard))
colSums(is.na(df_discard))
# ii. Replace by average (numerical) and most frequent (categorical)
df_clean<-df_nmes
df_clean$income[is.na(df_clean$income)]<-mean(df_clean$income,na.rm=TRUE)
df_clean$school[is.na(df_clean$school)]<-mean(df_clean$school,na.rm=TRUE)
# most frequent value is found with table
print(table(df_clean$health))
health_mode<-names(which.max(table(df_clean$health)))
df_clean$health[is.na(df_clean$health)]<-health_mode
print(table(df_clean$region))
region_mode<-names(which.max(table(df_clean$region)))
df_clean$region[is.na(df_clean$region)]<-region_mode
colSums(is.na(df_clean))

# Step 3: Noise data
# check noise in categorical features
print(table(df_clean$gender))
print(table(df_clean$married))
print(table(df_clean$health))
print(table(df_clean$adl))
print(table(df_clean$region))
print(table(df_clean$afam))
print(table(df_clean$employed))
print(table(df_clean$insurance))
print(table(df_clean$medicaid))
# check noise in numerical features
summary(df_clean$age)
summary(df_clean$hospital)
par(mfrow=c(1,2))
boxplot(df_clean$age,main="Age (before noise handling)",ylab="age")
boxplot(df_clean$hospital,main="Hospital (before noise handling)",ylab="hospital")
# handling noise in categorical features: replace by most frequent value
gender_mode<-names(which.max(table(df_clean$gender)))
df_clean$gender[df_clean$gender!="male" & df_clean$gender!="female"]<-gender_mode
married_mode<-names(which.max(table(df_clean$married)))
df_clean$married[df_clean$married!="yes" & df_clean$married!="no"]<-married_mode
print(table(df_clean$gender))
print(table(df_clean$married))
# handling noise in numerical features: replace by average / median of the normal values
print(sum(df_clean$age>12))
print(sum(df_clean$hospital>20))
age_mean<-mean(df_clean$age[df_clean$age<=12])
df_clean$age[df_clean$age>12]<-age_mean
hospital_median<-median(df_clean$hospital[df_clean$hospital<=20])
df_clean$hospital[df_clean$hospital>20]<-hospital_median
summary(df_clean$age)
summary(df_clean$hospital)
par(mfrow=c(1,2))
boxplot(df_clean$age,main="Age (after noise handling)",ylab="age")
boxplot(df_clean$hospital,main="Hospital (after noise handling)",ylab="hospital")

# Step 4: Invalid data
# counts cannot be negative
print(sum(df_clean$visits<0))
print(sum(df_clean$nvisits<0))
print(sum(df_clean$ovisits<0))
print(sum(df_clean$novisits<0))
print(sum(df_clean$emergency<0))
print(sum(df_clean$hospital<0))
print(sum(df_clean$chronic<0))
print(sum(df_clean$school<0))
print(sum(df_clean$income<0))
print(sum(df_clean$age<0))
# handling invalid data: replace by median of the valid values
visits_median<-median(df_clean$visits[df_clean$visits>=0])
df_clean$visits[df_clean$visits<0]<-visits_median
emergency_median<-median(df_clean$emergency[df_clean$emergency>=0])
df_clean$emergency[df_clean$emergency<0]<-emergency_median
chronic_median<-median(df_clean$chronic[df_clean$chronic>=0])
df_clean$chronic[df_clean$chronic<0]<-chronic_median
income_median<-median(df_clean$income[df_clean$income>=0])
df_clean$income[df_clean$income<0]<-income_median
print(sum(df_clean$visits<0))
print(sum(df_clean$emergency<0))
print(sum(df_clean$chronic<0))
print(sum(df_clean$income<0))
summary(df_clean)
write.csv(df_clean,"NMES1988_cleaned.csv",row.names=FALSE)

# Step 5: Data normalization and transformation
df_norm<-df_clean
# transformation: square root of income because it is highly skewed
par(mfrow=c(1,2))
hist(df_norm$income,main="Income (before transformation)",xlab="income",col="lightblue")
df_norm$income<-sqrt(df_norm$income)
hist(df_norm$income,main="Income (after sqrt transformation)",xlab="sqrt(income)",col="lightblue")
# normalization: min-max normalization of numerical features
df_norm$nvisits<-(df_norm$nvisits-min(df_norm$nvisits))/(max(df_norm$nvisits)-min(df_norm$nvisits))
df_norm$ovisits<-(df_norm$ovisits-min(df_norm$ovisits))/(max(df_norm$ovisits)-min(df_norm$ovisits))
df_norm$novisits<-(df_norm$novisits-min(df_norm$novisits))/(max(df_norm$novisits)-min(df_norm$novisits))
df_norm$emergency<-(df_norm$emergency-min(df_norm$emergency))/(max(df_norm$emergency)-min(df_norm$emergency))
df_norm$hospital<-(df_norm$hospital-min(df_norm$hospital))/(max(df_norm$hospital)-min(df_norm$hospital))
df_norm$chronic<-(df_norm$chronic-min(df_norm$chronic))/(max(df_norm$chronic)-min(df_norm$chronic))
df_norm$age<-(df_norm$age-min(df_norm$age))/(max(df_norm$age)-min(df_norm$age))
df_norm$school<-(df_norm$school-min(df_norm$school))/(max(df_norm$school)-min(df_norm$school))
df_norm$income<-(df_norm$income-min(df_norm$income))/(max(df_norm$income)-min(df_norm$income))
# encoding of categorical features
df_norm$afam<-ifelse(df_norm$afam=="yes",1,0)
df_norm$gender<-ifelse(df_norm$gender=="male",1,0)
df_norm$married<-ifelse(df_norm$married=="yes",1,0)
df_norm$employed<-ifelse(df_norm$employed=="yes",1,0)
df_norm$insurance<-ifelse(df_norm$insurance=="yes",1,0)
df_norm$medicaid<-ifelse(df_norm$medicaid=="yes",1,0)
df_norm$adl<-ifelse(df_norm$adl=="normal",1,0)
df_norm$health<-ifelse(df_norm$health=="poor",0,ifelse(df_norm$health=="average",1,2))
df_norm$region_midwest<-ifelse(df_norm$region=="midwest",1,0)
df_norm$region_northeast<-ifelse(df_norm$region=="northeast",1,0)
df_norm$region_west<-ifelse(df_norm$region=="west",1,0)
df_norm$region<-NULL
head(df_norm)
str(df_norm)
summary(df_norm)
write.csv(df_norm,"NMES1988_normalized.csv",row.names=FALSE)

# Step 6: Outliers
par(mfrow=c(2,5))
out_visits<-boxplot(df_clean$visits,main="visits")$out
out_nvisits<-boxplot(df_clean$nvisits,main="nvisits")$out
out_ovisits<-boxplot(df_clean$ovisits,main="ovisits")$out
out_novisits<-boxplot(df_clean$novisits,main="novisits")$out
out_emergency<-boxplot(df_clean$emergency,main="emergency")$out
out_hospital<-boxplot(df_clean$hospital,main="hospital")$out
out_chronic<-boxplot(df_clean$chronic,main="chronic")$out
out_age<-boxplot(df_clean$age,main="age")$out
out_school<-boxplot(df_clean$school,main="school")$out
out_income<-boxplot(df_clean$income,main="income")$out
print(paste("visits:",length(out_visits)))
print(paste("nvisits:",length(out_nvisits)))
print(paste("ovisits:",length(out_ovisits)))
print(paste("novisits:",length(out_novisits)))
print(paste("emergency:",length(out_emergency)))
print(paste("hospital:",length(out_hospital)))
print(paste("chronic:",length(out_chronic)))
print(paste("age:",length(out_age)))
print(paste("school:",length(out_school)))
print(paste("income:",length(out_income)))

# Step 7: Descriptive statistics
summary(df_clean)
print(mean(df_clean$visits))
print(median(df_clean$visits))
print(sd(df_clean$visits))
print(mean(df_clean$age))
print(sd(df_clean$age))
print(mean(df_clean$school))
print(sd(df_clean$school))
print(mean(df_clean$income))
print(sd(df_clean$income))
# histograms of numerical features
par(mfrow=c(2,5))
hist(df_clean$visits,main="Visits",xlab="visits",col="lightblue")
hist(df_clean$nvisits,main="Nvisits",xlab="nvisits",col="lightblue")
hist(df_clean$ovisits,main="Ovisits",xlab="ovisits",col="lightblue")
hist(df_clean$novisits,main="Novisits",xlab="novisits",col="lightblue")
hist(df_clean$emergency,main="Emergency",xlab="emergency",col="lightblue")
hist(df_clean$hospital,main="Hospital",xlab="hospital",col="lightblue")
hist(df_clean$chronic,main="Chronic",xlab="chronic",col="lightblue")
hist(df_clean$age,main="Age",xlab="age",col="lightblue")
hist(df_clean$school,main="School",xlab="school",col="lightblue")
hist(df_clean$income,main="Income",xlab="income",col="lightblue")
# bar plots of categorical features
par(mfrow=c(3,3))
barplot(table(df_clean$health),main="Health",col="lightgreen")
barplot(table(df_clean$adl),main="Adl",col="lightgreen")
barplot(table(df_clean$region),main="Region",col="lightgreen")
barplot(table(df_clean$afam),main="Afam",col="lightgreen")
barplot(table(df_clean$gender),main="Gender",col="lightgreen")
barplot(table(df_clean$married),main="Married",col="lightgreen")
barplot(table(df_clean$employed),main="Employed",col="lightgreen")
barplot(table(df_clean$insurance),main="Insurance",col="lightgreen")
barplot(table(df_clean$medicaid),main="Medicaid",col="lightgreen")

# Step 8: Data set split (80% training and 20% testing)
set.seed(123)
train_index<-sample(1:nrow(df_norm),round(0.8*nrow(df_norm)))
train_df<-df_norm[train_index,]
test_df<-df_norm[-train_index,]
print(nrow(train_df))
print(nrow(test_df))
write.csv(train_df,"NMES1988_train.csv",row.names=FALSE)
write.csv(test_df,"NMES1988_test.csv",row.names=FALSE)

# Step 9: Feature selection (regression model, target is visits)
model_all<-lm(visits~nvisits+ovisits+novisits+emergency+hospital+health+chronic+adl+age+afam+gender+married+school+income+employed+insurance+medicaid+region_midwest+region_northeast+region_west,data=train_df)
summary(model_all)
# keep only the features with p-value less than 0.05 and fit the model again
model_selected<-lm(visits~nvisits+novisits+emergency+hospital+health+chronic+school+insurance+medicaid,data=train_df)
summary(model_selected)
