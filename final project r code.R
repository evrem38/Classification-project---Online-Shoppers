library(ggplot2) #package loaded to help display plots later on
library(leaps) #package loaded for carrying out best subset selection
install.packages('tree')
library(tree) #package used for constructing classification and regression trees


data<-read.csv("online_shopping.csv")  #import the dataset
set.seed(1) #enables us to replicate the results found for this analysis
#explore the data set
head(data) #shows the first 6 rows of the dataset
dim(data) #number of rows (number of online shoppers analysed) and the number of columns (number of variables used to analyse the intention of online shoppers, one is the target variable 'revenue') 
names(data) #titles of each column/variable included
str(data) #how each variable is displayed (category, continuous, qualitative etc), lets us see how our target variable of revenue is input
colSums(is.na(data)) #check for missing data - told by original data source that there are no missing values, found to be the case
summary(data) #summarises each column (variable), provides median, upper and lower quartiles, and minimum/maximum values, doesnt appear to be any outliers in the data set (minimum and maximum values are not extreme, only high for variables in which it is expected for them to be high)
sum(duplicated(data)) #the number of duplicated rows (rows where the entries for each variable are the same), potential for errors in the data that certain customers' data has been entered more than once, we will not remove these rows as we do not have any form of customer identification to confirm as to whether or not rows have been duplicated, it is possible that more than one customer has the same values for each variable due to the categorical, binary and integer nature of most variables (small range of values that can be taken so are likely to appear many times)
ggplot(data,aes(x=factor(Revenue)))+geom_bar()+labs(title="Distribution of Purchase Intention for Online Shopping Sessions",x="Purchase Made",y="Number of Sessions")+theme_minimal()

#convert variables from text variables to factors so they can be used in R, tables of each categorical variable shown before to decide which category should be used as the reference category (reference category decided by which category was most frequently occurring)
table(data$Revenue)
data$Revenue<-as.integer(data$Revenue) #TRUE and FALSE is now 0 and 1 respectively
table(data$Weekend)
data$Weekend<-factor(data$Weekend,levels=c(FALSE,TRUE)) #FALSE refers to the day of the week being a weekday (Monday through to Friday), TRUE refers to the day of the week being a weekend (Saturday or Sunday)
table(data$VisitorType)
data$VisitorType<-factor(data$VisitorType,levels=c("Returning Visitor","New Visitor","Other")) #returning visitor is the reference category here
table(data$Month) #see that January and April are not included in this dataset so do not need to input them as a category for the factor month
data$Month<-factor(data$Month,levels=c("May","Feb","Mar","June","JUl","Aug","Sep","Oct","Nov","Dec")) #May is the reference category here, January and April did not occur in the data
table(data$OperatingSystems)
data$OperatingSystems<-factor(data$OperatingSystems,levels=c(2,1,3:8)) #code 2 is the reference category
table(data$Browser)
data$Browser<-factor(data$Browser,levels=c(2,1,3:13)) #code 2 is the reference category
table(data$Region)
data$Region<-factor(data$Region,levels=1:9) #code 1 is the reference category
table(data$TrafficType)
data$TrafficType<-factor(data$TrafficType,levels=c(2,1,3:20)) #code 2 is the reference category


#exploratory data analysis
table(data$Revenue) #table displaying the outcomes of the target variable
prop.table(table(data$Revenue))*100 #table displaying the outcomes of the target variable (proportion in each of the binary outcomes), tells us that if our model was to just predict a 'FALSE' for every customer in the data set, it would result in 84.53% accuracy (this becomes our baseline of accuracy for our models that shall be developed)
#create plots to show impact of each variable on the revenue outcome (factor 'Revenue')
