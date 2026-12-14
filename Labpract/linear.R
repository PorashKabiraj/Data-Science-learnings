
credit <- c(100,120,50,83,32,49,NA,130,20,93)
study_hour <- c(4,6,3,5,-2,5,NA,4,8,1)
cgpa <- c(3.4,3.9,3.2,3.8,3.5,3.85,3.2,-3.5,NA,3.1)
scholarship<-c(FALSE,TRUE,FALSE,TRUE,FALSE,TRUE,FALSE,TRUE,TRUE,FALSE)
df_stu <- data.frame(credit,study_hour,cgpa,scholarship)

#handle missing value, invalid value
#explatory data analysis
#visualization
#create regression problem
#Linear Regression

getwd()

str(df_stu)
head(df_stu)

df_stu$credit <- ifelse(df_stu$credit < 0, NA, df_stu$credit)
df_stu$study_hour <- ifelse(df_stu$study_hour < 0, NA, df_stu$study_hour)
df_stu$cgpa <- ifelse(df_stu$cgpa < 0 | df_stu$cgpa > 4.0, NA, df_stu$cgpa)

df_stu_clean <- na.omit(df_stu)

df_stu$credit <- ifelse(is.na(df_stu$credit), mean(df_stu$credit, na.rm = TRUE), df_stu$credit)
df_stu$study_hour <- ifelse(is.na(df_stu$study_hour), mean(df_stu$study_hour, na.rm = TRUE), df_stu$study_hour)
df_stu$cgpa <- ifelse(is.na(df_stu$cgpa), mean(df_stu$cgpa, na.rm = TRUE), df_stu$cgpa)

df_stu$scholarship <- as.factor(df_stu$scholarship)

str(df_stu)
summary(df_stu)

min(df_stu$cgpa)
max(df_stu$cgpa)
mean(df_stu$cgpa)
sd(df_stu$cgpa)

table(df_stu$scholarship)


barplot(table(df_stu$cgpa))


df_stu$credit<- as.factor(df_stu$credit)

plot (df_stu$credit,horiz=TRUE)

barplot(df_stu$study_hour)

pie(table(df_stu$study_hour))


x<-df_stu$credit
h<-hist(x,
        breaks=12,
        col="red",
        xlab="Credit",
        main="Credit Taken")

boxplot(df_stu$credit)

#Regression Problem

x1<-df_stu$credit
x2<-df_stu$study_hour
y<-df_stu$cgpa
model<-lm(y~x1+x2)
summary(model)

par(mfrow=c(1,2))

#Credit (x1) vs CGPA (y)
plot(x1, y, 
     main="Credit vs CGPA", 
     xlab="Credit (x1)", 
     ylab="CGPA (y)", 
     pch=16, col="green")
abline(lm(y ~ x1+x2), col="red", lwd=2)

#Study Hour (x2) vs CGPA (y)
plot(x2, y, 
     main="Study Hour vs CGPA", 
     xlab="Study Hour (x2)", 
     ylab="CGPA (y)", 
     pch=16, col="green")
abline(lm(y ~ x2), col="red", lwd=2)

#x1+x2 vs y
plot(x1, y, 
     main="x1+x2 vs y", 
     xlab="Credit (x1)+CGPA (x2)", 
     ylab="CGPA (y)", 
     pch=16, col="green")
abline(lm(y ~ x1+x2), col="red", lwd=2)

