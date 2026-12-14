#Missing values
#Noisy values
#Data types and  Conversion
#Transformation
### min max normalization 


student_name<-c("Richard","Jonathon","Sakib","Kalam","Kain")
study_hours<-c(3.3,4,5,2,6)
cgpa<-c(3.1,3.4,3.8,2.9,3.9)
scholarship<-c("No","No","Yes","No","Yes")

student_df<-data.frame(student_name,study_hours,cgpa,scholarship)
write.csv(student_df,"Lab4/student.csv")

#Transformation
student_df$scholarship<-ifelse(student_df$scholarship=="Yes",1,0)

# Regression Task
x<-data.frame(student_df$study_hours,student_df$scholarship)
y<-data.frame(student_df$cgpa)

# Classification Task
x<-data.frame(student_df$study_hours,student_df$cgpa)
y<-data.frame(student_df$scholarship)


new_student_df<-read.csv("Lab4/student.csv",sep=",")

colSums(is.na(new_student_df))

new_student_df<-na.omit(new_student_df)




new_student_df$cgpa[is.na(new_student_df$cgpa)] <- mean(new_student_df$cgpa, na.rm = TRUE)
new_student_df$scholarship<-ifelse(new_student_df$scholarship=="Yes",1,0)


new_student_df$scholarship[is.na(new_student_df$scholarship)] <- median(new_student_df$scholarship, na.rm = TRUE)
