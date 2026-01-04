#byteweaver.



# -------------DATA IMPORTATION--------------

#import data
Student_Placement = read.csv("data/Placement_Data_Full_Class.csv")
Student_Placement

#to increase limit of max print
options(max.print = 10000000)#installing packages





# -------------DATA PRE-PROCESSING------------
# install.packages("dplyr")
library(dplyr)

# install.packages("ggplot2")
library(ggplot2)

# install.packages("tidyverse")
library(tidyverse)
library(magrittr)

#installing conflicted packages
# install.packages("devtools")
# devtools::install_github("r-lib/conflicted")
library(conflicted)
library(dplyr)
conflicts_prefer(dplyr::filter)
conflicts_prefer(dplyr::lag)

# install.packages("ggpubr")
library(ggpubr)

# install.packages("crayon")
library(crayon)

# install.packages("ggmosaic")
library(ggmosaic)

library(hrbrthemes)

# install.packages("wesanderson")
library(wesanderson)

# install.packages("ggmisc")
library(ggpubr)

# install.packages("RColorBrewer")
library(RColorBrewer)

library(plotrix)







# To view installed packages
rownames(installed.packages())





# ----------DATA IMPORTATION----------

#import data
Student_Placement = read.csv("data/Placement_Data_Full_Class.csv")
Student_Placement

#to increase limit of max print
options(max.print = 10000000)


#To view the datatype of the data set
class(Student_Placement)

#To view number of columns in the data set
length(Student_Placement)

#To view number of columns in the data set
ncol(Student_Placement)

#To view number of rows in the data set
nrow(Student_Placement)

#To view the summary of the data set
summary(Student_Placement)







# ------------ADDITIONAL FEATURES----------

# To glimpse through data
glimpse(Student_Placement)



# To view the entries of 44th row
Student_Placement[64,]


#to view the column names
colnames(Student_Placement)

# ------DATA PRE-PROCESSING------

#To rename column titles
Student_Placement = Student_Placement %>% rename(S_No = sl_no, Gender = gender, Age = age, Address = address, 
                                                 Mother_Education = Medu, Father_Education = Fedu, Mother_Job = Mjob, Father_Job = Fjob, 
                                                 Family_Support = famsup, Paid = paid, Activities = activities, Internet = internet,
                                                 SSC_P = ssc_p, SSC_B = ssc_b,  
                                                 HSC_P = hsc_p, HSC_B = hsc_b, HSC_S = hsc_s,
                                                 Degree_P = degree_p, Degree_S = degree_t, Work_Experience = workex, Entrytest_P = etest_p, 
                                                 Specialisation = specialisation, MBA_P = mba_p, Placement_Status = status, Salary = salary)


#To view data set in tabular form
View(Student_Placement)


# -----EXTRA-----

#To check for missing values or NA count in the data set 
any(is.na(Student_Placement))

#To check for missing values or NA count in the data set in a table format
table(is.na(Student_Placement))

#To check for missing values or NA count in the data set for all the columns updated after changing renaming
sapply(Student_Placement, function(x) sum(is.na(x)))
#
sapply(Student_Placement,class)


# --Converting columns into appropriate data types--
Student_Placement = as.data.frame(unclass(Student_Placement), stringsAsFactors = TRUE)
sapply(Student_Placement,class)






#------------QUESTIONS AND ANALYSIS-----------





# --- Question 1: What are the total number of students and their placement status? ---


# --Analysis 1.1: To find the total number of students and their placement status--

Placed = nrow(filter(Student_Placement, Placement_Status == "Placed"))
not_placed = nrow(filter(Student_Placement, Placement_Status == "Not Placed"))

message(white$bold$italic("\nTotal number of students: "), blue$bold(nrow(Student_Placement))) %>%
  
  message(white$bold$italic("\nTotal number of students who got Placed: "), green$bold(Placed)) %>% 
  
  message(white$bold$italic("Total number of students who did not get Placed: "), red$bold(not_placed))






# --- Question 2: What are the different variables that affect the student's  placement status? ---


# --Analysis 2.1: Plotting a graph to find the total number of students and their placement status--
# Plotting a PIE-CHART to find the placement status based on the total number of students
students = c(Placed, not_placed)
placed_data = round(100 * (students)/sum(students), 2)

pie(x = c(Placed, not_placed),labels = paste(sep = " ", placed_data, "%"), clockwise = TRUE, 
    col = c("slategray1", "thistle"), main = "Total percentage of students")
legend("bottomright", c("Placed", "Not Placed"), cex = 0.64, fill = c("slategray1", "thistle"))





# --Analysis 2.2: To analyze if the student's age affect their placement status--
#Plotting a BOX-PLOT to find the placement status and students' age

as.data.frame(Student_Placement %>% group_by(Placement_Status, Age) %>% count()) 
Student_Placement %>% ggplot(aes(x = Placement_Status, y = Age )) + 
  geom_boxplot(color = c("tomato4", "seagreen4"), fill = c("tomato4", "seagreen4"), alpha = 0.55) + 
  labs(x = "Placement Status", y = "Age", title = "Placement Status based on students' age")



# --Analysis 2.3: To find if the student's gender affects their placement status--
# Plotting a BAR-PLOT to view the placement status vs gender of the students

as.data.frame(Student_Placement %>% group_by(Gender) %>% count())     
Student_Placement %>% ggplot(aes(x = Gender, fill = Placement_Status)) + 
  geom_bar(position = position_dodge(0.8), alpha = .75, width = 0.8) + 
  scale_fill_manual(values=c("black", "lightgrey")) +
  geom_text(aes(label = ..count..), stat = "count", position=position_dodge(width = 0.8), vjust =  3, color = "blue", size = 3) + 
  labs(x = "Gender", y = "Rate", stat = "count", title = "Placement status based on gender") + ylim(0, 4500) +
  theme(plot.title = element_text(size=10, face="bold"), axis.title.x = element_text(size=8), axis.title.y = element_text(size=8))



# --Analysis 2.4 To analyze if the student's work experience affect their placement status--
# Plotting MOSAIC-PLOT to view the placement status based on the work experience of the students

as.data.frame(Student_Placement %>% group_by(Work_Experience) %>% count())
mosaicplot(Work_Experience~Placement_Status,data = Student_Placement, border = "navyblue", col = c("seagreen3", "lightsteelblue3"), 
           main = "Placement statu1s based on work experience", xlab = "Work_Experience", ylab = "Placement_Status", las = 1)
           



# --Analysis 2.5 To analyze if the student's extracurricular activities affect their placement status--
# Plotting MOSAIC-PLOT to view the placement status based on the extracurricular activities of the students

as.data.frame(Student_Placement %>% group_by(Activities) %>% count())
mosaicplot(Activities~Placement_Status,data = Student_Placement, col =  c("tan3", "tan4"), 
           main = " Mosaic Plot", sub = "Placement status based on activities", xlab = "Activities", ylab = "Placement_Status",
           border = "navyblue", las = 0.3 , off = 10, shade = FALSE )



# --Analysis 2.6 To analyze if the student's address affect their placement status--
# Plotting BAR-PLOT to view the placement status based on the address of the students

Student_Placement %>%filter(Placement_Status == "Placed" )%>% ggplot(aes(x = Address,  fill = Address))+
  geom_bar(stat = "count") + 
  geom_text(aes(label = ..count..), stat = "count", vjust =  5.3, color = "black", size = 3) + 
  labs(x = "Address", y = "Frequency", title = "Placement status based on student's address") + ylim(0, 5000)+ 
  scale_fill_brewer(palette="Pastel2") +theme_classic()



# --Analysis 2.7 To analyze if the student's family support affect their placement status--
# Plotting MOSAIC-PLOT to view the placement status based on the extracurricular activities of the students

as.data.frame(Student_Placement %>% group_by(Family_Support) %>% count())
mosaicplot(Family_Support~Placement_Status,data = Student_Placement, color = "yellow3", 
           main = " Mosaic Plot", sub = "Placement status based on family support",
           xlab = "Family_Support", ylab = "Placement_Status",
           las = 1 , off = 10, shade = FALSE, border = "navyblue")
           



# --Analysis 2.8 To analyze if the student's paid classes affect their placement status--
# Plotting POINT_GRAPH to view the placement status based on the paid classes of the students

Student_Placement %>% select( Paid, Placement_Status) %>% 
  group_by(Placement_Status = Placement_Status, Paid_Classes = Paid) %>% 
  dplyr::summarise(Frequency = n()) %>% ggplot(aes(x = Placement_Status, y = Frequency, color = Paid_Classes)) + 
  geom_point() + labs(title = "Relationship between paid classes and placement status") + theme_minimal() 




# --Analysis 2.9 To analyze if student's internet access affect their placement status--
# Plotting a 3D PIE CHART to view the placement status based on the internet access of the students
  

#Students with internet access
internet0 = filter(Student_Placement, Internet == "yes")
Pie0Internet = subset(internet0, select = c(Internet,Placement_Status ))

i1 = table(internet0$Placement_Status)
p1 = round(i1/sum(i1)*100, digits = 2)
t1 = paste(names(i1), " = ", p1, "%", sep = "")

pie3D(i1, main = "Students with Internet Access", sub = "Placement Status VS Internet Access" , explode = 0.5, labels = t1, col = c("navajowhite2", "rosybrown3"))


#Students without internet access
internet1 = filter(Student_Placement, Internet == "no")
Pie0Internet = subset(internet1, select = c(Internet,Placement_Status ))

i2 = table(internet1$Placement_Status)
p2 = round(i2/sum(i2)*100, digits = 2)
t2 = paste(names(i2), " = ", p2, "%", sep = "")

pie3D(i2, main = "Students without Internet Access", sub = "Placement Status VS Internet Access" , explode = 0.5, labels = t2, col = c("aquamarine3", "honeydew4"))







#-------------------SSC-------------------------

# ---Question 3: How does the performance in Secondary School (SSC) affect the students' placement?---


# --Analysis 3.1: To find the minimum, maximum and average of the SSC Board details acquired by the students--

min(Student_Placement$SSC_P) 
max(Student_Placement$SSC_P) 
mean(Student_Placement$SSC_P)



# --Analysis 3.2: TO analyze the relation between SSC board and student's placement status --
# To find and filter the SSC data based on the placement statement
SSC_board = unique(Student_Placement$SSC_B)
SSC_board


for (x in SSC_board)
{
  sscst_p = filter(Student_Placement, Placement_Status == "Placed")
  sscst_up = filter(Student_Placement, Placement_Status == "Not Placed")
  st1 = filter(sscst_p, SSC_B == x)
  st2 = filter(sscst_up, SSC_B == x)
  message(white$bold("\nBoard: \t"), blue$italic$bold(x))
  message(white$bold("Total number of who got Placed students: "), green$italic$bold(nrow(st1)))
  message(white$bold("Total number of who did not get Placed students: "), green$italic$bold(nrow(st2)))
}


# --Analysis 3.3: To analyze the SSC_Board mark percentages and the placement status--
#Plotting a HISTOGRAM to analyze the placement status based on SSC Percentage

as.data.frame(Student_Placement %>% group_by(SSC_P) %>% count()) 
Student_Placement %>% ggplot(aes(x = SSC_P, fill = Placement_Status, color = Placement_Status)) +
  geom_histogram(color = "navyblue", binwidth = 7) + ylim (0,3000) +
  labs(x = "SSC Mark Percentage", y = "Frequency", title = "Relationship between SSC % and placement status")+ 
  theme_bw() + scale_fill_manual(values=c("lightpink3", "lightpink4"))
legend (1, legend = c("Not Placed","Placed"), cex = 1, border = "black", fill = c("lightpink3","lightpink4"))








#---------------HSC---------------------------




# ---Question 4: How does the performance in Higher Secondary School (SSC) affect the students' placement?---

# --Analysis 4.1: To find the minimum, maximum and average of the SSC Board details acquired by the students--

min(Student_Placement$HSC_P) 
max(Student_Placement$HSC_P) 
mean(Student_Placement$HSC_P)



# --Analysis 4.2: TO analyze the relation between SSC board and student's placement status --

HSC_board = unique(Student_Placement$HSC_B)
HSC_board


for (x in HSC_board)
{
  hscst_p = filter(Student_Placement, Placement_Status == "Placed")
  hscst_up = filter(Student_Placement, Placement_Status == "Not Placed")
  st01 = filter(sscst_p, HSC_B == x)
  st02 = filter(hscst_up, HSC_B == x)
  message(white$bold("\nBoard: \t"), blue$italic$bold(x))
  message(white$bold("Total number of who got Placed students: "), green$italic$bold(nrow(st01)))
  message(white$bold("Total number of who did not get Placed students: "), green$italic$bold(nrow(st02)))
}



# --Analysis 4.3: To analyze the HSC_Board mark percentages and the placement status--

# Plotting a HISTOGRAM to analyze the Placement status based on HSC Percentage

as.data.frame(Student_Placement %>% group_by(HSC_P, Placement_Status ) %>% count())
Student_Placement %>% ggplot(aes(x = HSC_P, fill = Placement_Status, color = Placement_Status)) + 
  geom_histogram(color = "white", binwidth = 7) + ylim (0,3000) +
  labs(x = "HSC Mark Percentage", y = "Rate", title = "Relationship between HSC % and placement status")+ 
  theme_dark() + scale_fill_manual(values=c("yellow3", "yellowgreen"))



# --Analysis 4.4: To view the HSC Board, HSC Stream and frequency of students in a tabular form using knitr table function--

Student_Placement %>% select(HSC_B, HSC_S, Placement_Status) %>% filter(Placement_Status == "Placed") %>% 
  group_by(HSC_B = HSC_B, HSC_S = HSC_S) %>% 
  dplyr::summarise(Number_of_students = n(), .groups = 'drop') %>% knitr::kable()




# --Analysis 4.5: To analyze the frequency of data relating to HSC Board mark and HSC stream --

# Plotting a BAR-GRAPH to analyze the Placement status based on HSC Percentage
as.data.frame(subset(Student_Placement) %>% group_by(HSC_B, HSC_S) %>% count())
Student_Placement %>% group_by(HSC_B, HSC_S)%>% count() %>%
  ggplot(aes(x = HSC_B, y = n, fill = HSC_S)) +  
  geom_bar(stat = "identity", position = "dodge") + coord_flip() +
  scale_fill_manual(values = c("peachpuff1" , "indianred1","firebrick4" ))+ theme_dark() +
  theme(axis.text.x = element_text(vjust = 0,angle = 45)) +
  labs(x = "HSC Board", y = "Frequency", title = "Determining the frequency of HSC specialization in HSC board") 




# --Analysis 4.6: To view the HSC Board, HSC Stream and frequency of students in a tabular form using knitr table function--

Student_Placement %>% select(Placement_Status, HSC_B, HSC_S) %>% 
group_by(Frequency = n(),Placement_Status = Placement_Status , HSC_B = HSC_B, HSC_S = HSC_S) %>% 
  dplyr::summarise(Frequency = n()) %>% knitr::kable()




# --Analysis 4.7: To plot the HSC Board, HSC Stream, frequency and placement status of students 

as.data.frame(subset(Student_Placement) %>% group_by(Placement_Status, HSC_B, HSC_S) %>% count())
Student_Placement %>% group_by(Placement_Status, HSC_B, HSC_S) %>% count() %>%
  ggplot(aes(x = HSC_B, y = n, color = HSC_S, shape = Placement_Status)) + geom_point( size = 3, alpha = 0.8) + 
  scale_y_continuous(breaks = seq(880, 1060, 20)) +  facet_wrap(~ HSC_S)+ theme_grey() +
  labs(x = "Placement", y = "Frequency", title = "Placement status based on HSC Board and Specialisation") +
  scale_color_manual(values = c("lightgoldenrod4", "mediumseagreen", "orange3"))








#-------------------FAMILY BACKGROUND-------------------------

# ---Question 5: How does family background relate to students' placement?--

# --Analysis 5.1: Converting the student's mother's education and father's education as factors--

Student_Placement$Mother_Education = as.factor(Student_Placement$Mother_Education)
Student_Placement$Father_Education = as.factor(Student_Placement$Father_Education)




# --Analysis 5.2: To find unique levels of mother's and father education--

unique(Student_Placement$Mother_Education)
unique(Student_Placement$Father_Education)



# --Analysis 5.3: To find the different levels of parents' education along with their frequency--

as.data.frame(subset(Student_Placement, Placement_Status == "Placed") %>% group_by(Mother_Education, Father_Education) %>% count())

fe1 = Student_Placement %>% subset(Placement_Status == "Placed") %>% group_by(Placement_Status, Father_Education) %>% count()
me1 = Student_Placement %>% subset(Placement_Status == "Placed") %>% group_by(Placement_Status, Mother_Education) %>% count()



# --Analysis 5.4: To find the unique levels of jobs for both the parents--

Mother_job = unique(Student_Placement$Mother_Job)
Mother_job

Father_job = unique(Student_Placement$Father_Job)
Father_job



# --Analysis 5.5: To discover the level of education based on mother's education and how it affects the placement status-- 

for (x in Mother_job)
{
  me0 = filter(Student_Placement, Mother_Education == "0")
  me1 = filter(Student_Placement, Mother_Education == "1")
  me2 = filter(Student_Placement, Mother_Education == "2")
  me3 = filter(Student_Placement, Mother_Education == "3")
  me4 = filter(Student_Placement, Mother_Education == "4")
  mj0 = filter(me0, Mother_Job == x)
  mj1 = filter(me1, Mother_Job == x)
  mj2 = filter(me2, Mother_Job == x)
  mj3 = filter(me3, Mother_Job == x)
  mj4 = filter(me4, Mother_Job == x)
  message(blue$bold("\nMother's Job: \t\t\t\t\t"), blue$italic$bold(x))
  message(white$bold("None: \t\t\t\t\t\t"), red$italic(nrow(mj0)))
  message(white$bold("Primary Education: \t\t\t"), magenta$italic(nrow(mj1)))
  message(white$bold("Secondary Education: \t\t"), magenta$italic(nrow(mj2)))
  message(white$bold("Higher Secondary Education: \t"), magenta$italic(nrow(mj3)))
  message(white$bold("Higher Education: \t\t\t"), magenta$italic(nrow(mj4)))
}



# --Analysis 5.6: To discover the level of education based on father's education and how it affects the placement status--

for (x in Father_job)
{
  fe0 = filter(Student_Placement, Father_Education == "0")
  fe1 = filter(Student_Placement, Father_Education == "1")
  fe2 = filter(Student_Placement, Father_Education == "2")
  fe3 = filter(Student_Placement, Father_Education == "3")
  fe4 = filter(Student_Placement, Father_Education == "4")
  fj0 = filter(fe0, Father_Job == x)
  fj1 = filter(fe1, Father_Job == x)
  fj2 = filter(fe2, Father_Job == x)
  fj3 = filter(fe3, Father_Job == x)
  fj4 = filter(fe4, Father_Job == x)
  message(blue$bold("\nFather's Job: \t\t\t\t\t"), blue$italic$bold(x))
  message(white$bold("None: \t\t\t\t\t\t"), red$italic(nrow(fj0)))
  message(white$bold("Primary Education: \t\t\t"), magenta$italic(nrow(fj1)))
  message(white$bold("Secondary Education: \t\t"), magenta$italic(nrow(fj2)))
  message(white$bold("Higher Secondary Education: \t"), magenta$italic(nrow(fj3)))
  message(white$bold("Higher Education: \t\t\t"), magenta$italic(nrow(fj4)))
}




# --Analysis 5.7: To analyze whether mother's job help students to get placed--

# Plotting a HISTOGRAM to analyze how mother's job help in students placement status

ggplot(Student_Placement, aes(x = Mother_Job, fill = Placement_Status)) + 
  geom_histogram( position = position_dodge(), stat = "count", binwidth = 1) + 
  facet_wrap(~Mother_Job) + scale_x_discrete(limits = c("at_home", "health","teacher", "services", "other")) + 
  geom_text(aes(label = ..count..), vjust = 1.5,size = 3, stat = "count", 
            color = "black", position = position_dodge(0.9)) +
  scale_fill_manual(values = c( "lavenderblush2","linen" ))+
  labs(title = "Placement status based on mother's job", x ="Mother_Job", y ="Count")+ theme_dark() +
  theme(legend.position =  "left")





# --Analysis 5.8: To analyze whether father's job help students to get placed  by plotting a graph--

# Plotting a HISTOGRAM to analyze how mother's job help in students placement status

ggplot(Student_Placement, aes(x = Father_Job, fill = Placement_Status)) +
  geom_histogram(binwidth = 1, position = position_dodge2(), stat = "count") +
  facet_wrap(~Father_Job) + scale_x_discrete(limits = c("at_home", "health","teacher", "services", "other")) +
  geom_text(aes(label = ..count..), vjust = 0.5, size = 3, stat = "count",
            color = "black", position = position_dodge2(0.9)) +
  scale_fill_manual(values = c( "papayawhip","mintcream" ))+
  labs(x ="Father_Job", y ="Count", title = "Placement status based on father's job" )+ theme_minimal() +
  theme(legend.position =  "top", legend.background = element_rect(color = "black"))



# --Analysis 5.9: To analyze whether mother's education help students to get Placed  by plotting a graph--

# Plotting a HISTOGRAM to analyze how mother's education affect students' placement status

ggplot(Student_Placement, aes(x = Mother_Education, fill = Placement_Status)) +
  geom_histogram(binwidth = 1, position = position_dodge2(), stat = "count", color = "black") +
  geom_text(aes(label = ..count..), vjust = 1.5,size = 3, stat = "count",
            color = "black", position = position_dodge2(0.9)) +
  scale_fill_manual(values = c( "lightblue4","lightcoral" )) + 
  labs(title = "Placement status based on Mother's Education", x ="Mother_Education", y ="Count")+ 
  theme_classic() + theme(plot.background = element_rect(fill = "grey"))



# --Analysis 5.10: To analyze whether father's education help students to get placed  by plotting a graph--

# Plotting a HISTOGRAM to find how father's job help get students placed

ggplot(Student_Placement, aes(x = Father_Education, fill = Placement_Status)) +
  geom_histogram(binwidth = 1, position = position_dodge2(), stat = "count") +
  geom_text(aes(label = ..count..), vjust = 1.5,size = 3, stat = "count",
            color = "white", position = position_dodge2(0.9)) +
  scale_fill_manual(values = c( "khaki4","khaki2" ))+
  labs(x ="Father_Education", y ="Number of students",title = "Placement status based on Father's Education" )+ 
  theme_get() + theme(legend.position = "bottom")






# # --- Question UK2: How does family support and age?---
# # -Analysis UK2: to derivr the reltnship btw addresss and placement status-
#
ggplot(Student_Placement, aes(x= Family_Support, y= Age))+geom_boxplot(alpha= 0) + 
  geom_jitter(alpha = 0.5, width = 0.2, height = 0.2, color = "red") +
  labs(x = "Address", y = "Ages", title = "Comparison betweeen family support and age") + theme_classic()
summarise(Student_Placement,Distinction = sum(Age>=18 & Family_Support == TRUE))
# xxxx

            
            
            
            
            
            
            
            
            
            
            
            
            
            
            
            
            
            
            
            
#-------------------MBA-------------------------

# ---Question 6: How does student's performance in MBA help them with their placement?

# --Analysis 6.1: To find the minimum, maximum and average of MBA percentage details acquired by the students--

min(Student_Placement$MBA_P) 
max(Student_Placement$MBA_P) 
mean(Student_Placement$MBA_P)




# --Analysis 6.2: TO analyze the relation between MBA specialization and student's placement status --

MBA_specialisation = unique(Student_Placement$Specialisation)
MBA_specialisation


for (x in MBA_specialisation)
{
  mbast_p = filter(Student_Placement, Placement_Status == "Placed")
  mbast_up = filter(Student_Placement, Placement_Status == "Not Placed")
  st_01 = filter(mbast_p, Specialisation == x)
  st_02 = filter(mbast_up, Specialisation == x)
  message(white$bold("\nSpecilisation: \t"), blue$italic$bold(x))
  message(white$bold("Total number of who got Placed students: "), green$italic$bold(nrow(st_01)))
  message(white$bold("Total number of who did not get Placed students: "), green$italic$bold(nrow(st_02)))
}


# --Analysis 6.3: TO find how MBA marks and student's placement status are related --

# Plotting a BOX-PLOT to analyze the placement status based on MBA Percentage
S
as.data.frame(Student_Placement %>% group_by(MBA_P, Placement_Status) %>% count()) 
Student_Placement %>% ggplot(aes(x = MBA_P, y = Placement_Status, fill = Placement_Status, color = Placement_Status)) + 
  geom_boxplot(outlier.shape = 1, color = c("midnightblue", "firebrick4"), fill = c("midnightblue", "firebrick4"), alpha=0.5) +
  labs(x ="Percenatage range of MBA percentage", title = "Relationship between MBA marks and placement status")+ theme_dark() 




# --Analysis 6.4: Analyzing the MBA percentage based on MBA specialization and placement status--

# Plotting a LOLLIPOP-PLOT to display the MBA specialization based on MBA percentage of placed students

Student_Placement %>% filter(Placement_Status == "Placed") %>% group_by(Specialisation, MBA_P) %>% count() %>% 
  ggplot(aes(x = MBA_P, y = n, color = Specialisation)) +
  geom_point()+geom_segment(aes(x = MBA_P, xend = MBA_P, y = 0, yend = n))  + 
  labs(x = "MBA Percentage", y = "Frequency", title = "Specialization type based on MBA Percentage of Placed Students") + ylim (NA,120) + 
  scale_color_manual(values=c('blue4','darkmagenta')) + theme_ipsum_pub()+
  theme(plot.background = element_rect(fill = "aliceblue"))


# # --Analysis 6.9: TO find the relationship between MBA Percentage with respect to MBA specialization and placement tatus--
# 
# # Plotting a LINE-PLOT to analyze the MBA specialization based on MBA percentage of placed students
# Student_Placement %>% filter(Placement_Status == "Placed") %>% group_by(Specialisation, MBA_P) %>% count() %>% 
#   ggplot(aes(x = MBA_P, y = n, color = Specialisation)) +
#   geom_line(linewidth = 1) + scale_color_manual(values=c("coral4","forestgreen")) + theme_bw()+
#   labs(x = "MBA Percentage", y = "Frequency", title = "Specialization type based on MBA Percentage of Placed Students") 
# 
# aldy done as diff plot in 6.4





#----------------------------------------DEGREE-----------------------------------------------------
            
# ---Question 7: How does the degree performance affect the students' placement?---
            
# --Analysis 7.1: To find the minimum, maximum and average of degree percentage details acquired by the students--

min(Student_Placement$Degree_P) 
max(Student_Placement$Degree_P) 
mean(Student_Placement$Degree_P)
            
            
            
# --Analysis 7.2: TO analyze the relation between degree specialization and student's placement status --

Degree_specialisation = unique(Student_Placement$Degree_S)
Degree_specialisation


for (x in Degree_specialisation)
{
  dst_p = filter(Student_Placement, Placement_Status == "Placed")
  dst_up = filter(Student_Placement, Placement_Status == "Not Placed")
  st_1 = filter(dst_p, Degree_S == x)
  st_2 = filter(dst_up, Degree_S == x)
  message(white$bold("\nSpecilisation: \t"), blue$italic$bold(x))
  message(white$bold("Total number of who got Placed students: "), green$italic$bold(nrow(st_1)))
  message(white$bold("Total number of who did not get Placed students: "), green$italic$bold(nrow(st_2)))
}




# --Analysis 7.3: To analyze the Degree mark percentages and the placement status--

# Plotting a BOX PLOT to analyze the Placement status based on Degree Percentage

Student_Placement %>% ggplot(aes(x = Placement_Status, y = Degree_P, fill = Placement_Status, color = Placement_Status)) + 
  geom_boxplot(color =c( "hotpink4","green4"), outlier.shape = 1, alpha = 0.15) + 
  labs(y = "Degree Mark Percentage", x = "Placement_Status", title = "Relationship between degree % and placement status")+ 
  theme_cleveland() + scale_fill_manual(values=c("hotpink4", "green4"))




# -Analysis 7.4: Analyzing the degree percentage based on Degree Specialization and Placement Status-

# Plotting a LOLLIPOP-PLOT to display the degree Specialization based on degree Percentage of Placed Students

Student_Placement %>% filter(Placement_Status == "Placed") %>% group_by(Degree_S, Degree_P) %>% count() %>% 
  ggplot(aes(x = Degree_P, y = n, color = Degree_S)) + xlim(NA, 100)+ 
  geom_point() + geom_segment(aes(x = Degree_P, xend = Degree_P, y = 0, yend = n))+
  labs(x = "Degree Percentage", y = "Rate", title = "Specialization type based on Degree Percentage of Placed Students") +
  scale_color_manual(values=c('orangered','black','palegoldenrod')) + theme_light()



# Student_Placement %>% filter(Placement_Status == "Placed") %>% group_by(Degree_S, Degree_P) %>% count() %>% mutate(mycolor = ifelse(ggplot(aes(x = Degree_P, y = n))) +
#   geom_segment(aes(x = Degree_P, xend = Degree_P, y = 0, yend = n, color=c("black","blue"), size = 1.3 , alpha = 0.9))  +
#   labs(x = "Degree Percentage", y = "Rate", title = "Specialization type based on Degree Percentage of Placed Students") +
#   theme_light() + theme(legend.position = 'none', panel.border = element_blank())












#----------------------------ENTRYTEST----------------------------



# ---Question 8: How does the entry test performance affect the student's placement?---


# --Analysis 8.1: To find the minimum, maximum and average of the entrytest mark percentage acquired by the students--

min(Student_Placement$Entrytest_P) 
max(Student_Placement$Entrytest_P) 
mean(Student_Placement$Entrytest_P)




# --Analysis 8.2: To find the marks of entry test and sorting in ascending order --

sort(unique(Student_Placement$Entrytest_P), decreasing = FALSE)



#31
# ggplot(Student_Placement, aes(x = Entrytest_P, shape = Placement_Status, color = Placement_Status)) + 
#   geom_point(stat = "count") + 
#   scale_shape_manual(values = c(3,2)) + scale_color_brewer(palette = "Set2") + 
#   labs(x = "Entry Test Percentage", y = "Frequency", title = "Relationship betweeen entrytest marks and placement status")
# showing 3 points instaed of 2  
# LLLL
E

# --Analysis 8.3: To find the percentage of entry test and how it affects in the placement of students--

Student_Placement %>% group_by(Placement_Status, Entrytest_P) %>% count()%>% 
  ggplot(aes(x = Entrytest_P, fill = Placement_Status, color = Placement_Status)) +
  geom_histogram(binwidth = 1, alpha = 2.5)+
  labs(x = "Entry Test Percentage", y = "Frequency", title = "Relationship betweeen entrytest marks and placement status")+ 
  theme_grey() + scale_fill_brewer(palette = "BuPu")












#-----------------------------------SALARY------------------------------------------------


# ---Question 9: How does the salary and variables affect the character of the student placement?---

# --Analysis 9.1 - Determining the relationship between age and salary--

Age18 = subset(Student_Placement, Age == 18 & Placement_Status == "Placed")
Age19 = subset(Student_Placement, Age == 19 & Placement_Status == "Placed")
Age20 = subset(Student_Placement, Age == 20 & Placement_Status == "Placed")
Age21 = subset(Student_Placement, Age == 21 & Placement_Status == "Placed")
Age22 = subset(Student_Placement, Age == 22 & Placement_Status == "Placed") 
Age23 = subset(Student_Placement, Age == 23 & Placement_Status == "Placed")

ASal18 = round(mean(Age18$Salary), digits = 2)
ASal19 = round(mean(Age18$Salary), digits = 2)
ASal20 = round(mean(Age20$Salary), digits = 2)
ASal21 = round(mean(Age21$Salary), digits = 2)
ASal22 = round(mean(Age22$Salary), digits = 2)
ASal23 = round(mean(Age23$Salary), digits = 2)

Age_ASal = c(ASal18, ASal19, ASal20, ASal21, ASal22, ASal23)
Ages = c(18,19,20,21,22,23)
Ages_ASal = data.frame (Ages, Age_ASal)

ggplot (Ages_ASal, aes (x = Ages, y = Age_ASal)) + geom_line(linewidth = 1, color ="coral4") + 
  geom_text (aes(label = Age_ASal), size = 3, vjust = 1) + theme_modern_rc() +
  labs (title = "Relationship between age and student's salary", x = "Age", y = "Average Salary") 




# --Analysis 9.2 - TO find the relationship between gender and student's salary--

male_p = subset(Student_Placement, Gender == "M" & Placement_Status == "Placed")
female_p = subset(Student_Placement, Gender == "F" & Placement_Status == "Placed")

mp_ASal = round(mean(male_p$Salary), digits = 2)
mp_ASal
fp_ASal = round(mean(female_p$Salary), digits = 2)
fp_ASal

Gender_ASal = c(mp_ASal, fp_ASal)
genders = c("M","F")
total = data.frame (Gender_ASal, genders)
total

ggplot(total, aes(x = genders, y = Gender_ASal, fill = genders)) + geom_bar(stat = "identity") + 
  geom_text(aes(label = Gender_ASal), vjust = 1.5)+ scale_y_continuous(labels = scales :: comma)+
  labs (title = "Relationship between student's salary and gender", x = " Gender", y = "Student's salary")+ 
  theme_pubclean() +scale_fill_manual(values=c("salmon1","salmon3")) +theme(legend.position = "bottom")









#----------------------------------------ADDRESS------------------------------------

# ---Question 10: To find the relationship between student's residence place and related variables ---

# --Analysis 10.1 - To analyze the relationship of placed students with internet and family support from urban areas --

Student_Placement %>% 
  filter(Placement_Status == "Placed" & Address =="U" & Family_Support == "yes") %>%
  ggplot(aes(x = Internet, fill = Internet )) + geom_bar(stat = "count", color = "black") +
  geom_text(aes( label = ..count..), vjust = 0.3, stat = "count", size = 4, color = "black") + 
  scale_fill_manual(values = c("burlywood4","cadetblue"))+ theme_dark() +
  labs(subtitle =  "Placed students with internet and family support from urban areas" , x = "Family Support", y = "Frequency")




# --Analysis 10.2 - To analyze the relationship of placed students with internet and family support from urban areas with respect to gender --

Student_Placement %>% 
  filter(Placement_Status == "Placed" & Address =="U" & Family_Support == "yes" & Internet == "yes") %>%
  ggplot(aes(x = Gender, fill = Gender )) + 
  geom_bar(stat = "count", color = "black", size = 1) +
  geom_text(aes( label = ..count..), vjust = 3, stat = "count", linewidth = 3, color = "black") + 
  scale_fill_manual(values = c("bisque2","gray76"))+ theme_linedraw() +
  labs(subtitle =  "Placed students with internet, paid classes \nand family support from urban areas \nwith respect to gender", x = "Family Support", y = "Count") +
  theme(legend.position = "bottom", legend.background = element_rect(color = "black"))




# --Analysis 10.3 - To analyze the relationship of placed students with internet paid classes and family support from urban areas --

Student_Placement %>% 
  filter(Placement_Status == "Placed" & Address =="U" & Family_Support == "yes" & Internet == "yes") %>%
  ggplot(aes(x = Paid, fill = Paid )) + geom_bar(stat = "count", color = "black", size = 0.2) +
  geom_text(aes( label = ..count..), vjust = 10, stat = "count", linewidth = 2, color = "black") + 
  scale_fill_manual(values = c("antiquewhite4","coral3"))+ theme_grey() +
  labs(subtitle = "Placed students with internet, paid classes \nand family support from urban areas" , x = "Family Support", y = "Count")





# --Analysis 10.4 - To analyze the relationship of placed students with internet, extracurricular activities and family support from urban areas --

Student_Placement %>% 
  filter(Placement_Status == "Placed" & Address =="U" & Family_Support == "yes" & Internet == "yes") %>%
  ggplot(aes(x = Activities, fill = Activities )) + 
  geom_bar(stat = "count", color = "black", size = 1) +
  geom_text(aes( label = ..count..), vjust = 5, stat = "count", linewidth = 2, color = "black") + 
  scale_fill_manual(values = c("darkseagreen4","darkseagreen3"))+ theme_dark() +
  labs(subtitle =  "Placed students with internet, extracurricular activities \nand family support from urban areas" , x = "Family Support", y = "Count")+
  theme(legend.position = "left", legend.background = element_rect(color = "black"))





# --Analysis 10.5 - To analyze the relationship of placed students with internet and family support from urban areas \nwith respect to age --
Student_Placement %>% 
  filter(Placement_Status == "Placed" & Address =="U" & Family_Support == "yes" & Internet == "yes" ) %>%
  ggplot(aes(x = Age, fill =  Age )) + 
  geom_bar(stat = "count", color = "black", size = 1) +
  geom_text(aes( label = ..count..), vjust = 10, stat = "count", linewidth = 2, color = "black") + theme_bw() +
  labs(labs(x = "Family Support", y = "Count",
  subtitle =  "Placed students with internet and family support from urban areas \nwith respect to age") )




#------------EXTRA-CURRICULAR ACTIVITIES-------------------

# ---Question 11: To find the relationship between age and extra-curricular activities ---

# --Analysis 11.1 - TO analyze the relationship between age and extra-curricular activities and its corresponding frequency--

# Plotting a BAR_GRAPH to determine the relationship between age and extra-curricular activities
ggplot(Student_Placement, aes(x = Age, fill = Activities)) + geom_bar(stat = "count", position = "dodge", color = "black") +
  labs(title = "Placement status based on age of students and extra-curricular activities", x = "Age", y = "Number of students", 
       fill = "Extra-curriclar Activities"  ) +
  scale_fill_brewer(palette = "Set3") + theme_ft_rc()
