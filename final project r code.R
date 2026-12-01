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
ggplot(data,aes(x=BounceRates,fill=factor(Revenue)))+geom_histogram(aes(y=after_stat(density)),binwidth=0.005,position="identity",alpha=0.55)+labs(title="Bounce Rate by Purchase Outcome",x="Bounce Rate",y="Density",fill="Purchase (0/1)")+theme_minimal()
ggplot(data,aes(x=ExitRates,fill=factor(Revenue)))+geom_histogram(aes(y=after_stat(density)),binwidth=0.005,position="identity",alpha=0.55)+labs(title="Exit Rate by Purchase Outcome",x="Exit Rate",y="Density",fill="Purchase (0/1)")+theme_minimal()
ggplot(data,aes(x=log1p(Administrative),fill=factor(Revenue)))+geom_histogram(aes(y=after_stat(density)),binwidth=0.25,position="identity",alpha=0.55)+labs(title="Administrative Pages Visited by Purchase Outcome",x="log(1 + Number of Administrative Pages)",y="Density",fill="Purchase (0/1)")+theme_minimal() #log is used due to the data being skewed (long tail)
ggplot(data,aes(x=log1p(Administrative_Duration),fill=factor(Revenue)))+geom_histogram(aes(y=after_stat(density)),binwidth=0.5,position="identity",alpha=0.55)+labs(title="Time on Administrative Pages by Purchase Outcome",x="log(1 + Seconds)",y="Density",fill="Purchase (0/1)")+theme_minimal()
ggplot(data,aes(x=log1p(Informational),fill=factor(Revenue)))+geom_histogram(aes(y=after_stat(density)),binwidth=0.25,position="identity",alpha=0.55)+labs(title="Informational Pages Visited by Purchase Outcome",x="log(1 + Number of Informational Pages)",y="Density",fill="Purchase (0/1)")+theme_minimal()
ggplot(data,aes(x=log1p(Informational_Duration),fill=factor(Revenue)))+geom_histogram(aes(y=after_stat(density)),binwidth=0.5,position="identity",alpha=0.55)+labs(title="Time on Informational Pages by Purchase Outcome",x="log(1 + Seconds)",y="Density",fill="Purchase (0/1)")+theme_minimal()
ggplot(data,aes(x=log1p(ProductRelated),fill=factor(Revenue)))+geom_histogram(aes(y=after_stat(density)),binwidth=0.25,position="identity",alpha=0.55)+labs(title="Product Pages Visited by Purchase Outcome",x="log(1 + Number of Product Pages)",y="Density",fill="Purchase (0/1)")+theme_minimal()
ggplot(data,aes(x=log1p(ProductRelated_Duration),fill=factor(Revenue)))+geom_histogram(aes(y=after_stat(density)),binwidth=0.5,position="identity",alpha=0.55)+labs(title="Time on Product Pages by Purchase Outcome",x="log(1 + Seconds)",y="Density",fill="Purchase (0/1)")+theme_minimal()
ggplot(data,aes(x=log1p(PageValues),fill=factor(Revenue)))+geom_histogram(aes(y=after_stat(density)),binwidth=0.25,position="identity",alpha=0.55)+labs(title="Page Value by Purchase Outcome",x="log(1 + Page Value)",y="Density",fill="Purchase (0/1)")+theme_minimal()
ggplot(data,aes(x=SpecialDay,fill=factor(Revenue)))+geom_bar(position="fill",alpha=0.75)+labs(title="Purchases by Closeness to a Special Day",x="Special Day Value",y="Proportion of Sessions",fill="Purchase (0/1)")+theme_minimal()
ggplot(data,aes(x=Month,fill=factor(Revenue)))+geom_bar(position="fill",alpha=0.75)+labs(title="Purchases by Month",x="Month",y="Proportion of Sessions",fill="Purchase (0/1)")+theme_minimal()
ggplot(data,aes(x=OperatingSystems,fill=factor(Revenue)))+geom_bar(position="fill",alpha=0.75)+labs(title="Purchases by Operating System",x="Operating System Code",y="Proportion of Sessions",fill="Purchase (0/1)")+theme_minimal()
ggplot(data,aes(x=Browser,fill=factor(Revenue)))+geom_bar(position="fill",alpha=0.75)+labs(title="Purchases by Browser",x="Browser Code",y="Proportion of Sessions",fill="Purchase (0/1)")+theme_minimal()
ggplot(data,aes(x=Region,fill=factor(Revenue)))+geom_bar(position="fill",alpha=0.75)+labs(title="Purchases by Region",x="Region Code",y="Proportion of Sessions",fill="Purchase (0/1)")+theme_minimal()
ggplot(data,aes(x=TrafficType,fill=factor(Revenue)))+geom_bar(position="fill",alpha=0.75)+labs(title="Purchases by Traffic Type",x="Traffic Type Code",y="Proportion of Sessions",fill="Purchase (0/1)")+theme_minimal()
ggplot(data,aes(x=VisitorType,fill=factor(Revenue)))+geom_bar(position="fill",alpha=0.75)+labs(title="Purchases by Visitor Type",x="Visitor Type",y="Proportion of Sessions",fill="Purchase (0/1)")+theme_minimal()
ggplot(data,aes(x=Weekend,fill=factor(Revenue)))+geom_bar(position="fill",alpha=0.75)+labs(title="Purchases by Weekend or Weekday",x="Weekend",y="Proportion of Sessions",fill="Purchase (0/1)")+theme_minimal()


#split the data into training and testing classes (select 70% of the data for training, 30% is then used for testing)
train_no_rev<-sample(which(data$Revenue=="1"),size=floor(0.7*sum(data$Revenue=="1"))) #keep the training data proportional to the porportions of responses found in the original dataset for the outcome of revenue (True or False)
train_yes_rev<-sample(which(data$Revenue=="0"),size=floor(0.7*sum(data$Revenue=="0")))
train<-c(train_no_rev,train_yes_rev) #combine to make the training data
train_data<-data[train,] #create training data
test_data<-data[-train,] #create test data
prop.table(table(train_data$Revenue)) #check that the proportions of 'true' and 'false' outcomes for revenue in the training data is the same as the proportions seen in the original dataset
prop.table(table(train_data$Revenue)) #check the proportions for the test data set

#logistic regression model fit - using stepwise selection for variables to include in the optimal model
