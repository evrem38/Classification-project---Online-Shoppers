install.packages('tree','ggplot2','leaps','pROC')
library(ggplot2) #package loaded to help display plots later on
library(leaps) #package loaded for carrying out best subset selection
library(tree) #package used for constructing classification and regression trees
install.packages("pROC")
library(pROC)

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
data$Revenue<-as.integer(data$Revenue) #FALSE and TRUE is now 0 and 1 respectively, TRUE being purchase made, FALSE being no purchase made
table(data$Weekend)
data$Weekend<-factor(data$Weekend,levels=c(FALSE,TRUE)) #FALSE refers to the day of the week being a weekday (Monday through to Friday), TRUE refers to the day of the week being a weekend (Saturday or Sunday)
table(data$VisitorType)
data$VisitorType<-factor(data$VisitorType) #returning visitor is the reference category here
table(data$Month) #see that January and April are not included in this dataset so do not need to input them as a category for the factor month
data$Month<-factor(data$Month,levels=c("May","Feb","Mar","June","Jul","Aug","Sep","Oct","Nov","Dec")) #May is the reference category here, January and April did not occur in the data
table(data$OperatingSystems)
data$OperatingSystems<-factor(data$OperatingSystems,levels=c(2,1,3:8)) #code 2 is the reference category
table(data$Browser) #a couple of the categories have a very low number of sessions inside of them, which may cause errors when using cross validation, may want to exclude this predictor
data$Browser<-factor(data$Browser,levels=c(2,1,3:13)) #code 2 is the reference category
table(data$Region)
data$Region<-factor(data$Region,levels=1:9) #code 1 is the reference category
table(data$TrafficType) #can see that many categories of Traffic Type have a very low number of sessions inside of them, for this reason, this factor may not be useful especially when fitting the GLM and using cross validation
data$TrafficType<-factor(data$TrafficType,levels=c(2,1,3:20)) #code 2 is the reference category


#exploratory data analysis
table(data$Revenue) #table displaying the outcomes of the target variable
prop.table(table(data$Revenue))*100 #table displaying the outcomes of the target variable (proportion in each of the binary outcomes), tells us that if our model was to just predict a 'FALSE' for every customer in the data set, it would result in 84.53% accuracy (this becomes our baseline of accuracy for our models that shall be developed)
#create plots to show impact of each variable on the revenue outcome (factor 'Revenue')
#numerical predictors set against factor revenue, displayed using box plots
ggplot(data,aes(x=factor(Revenue),y=Administrative))+geom_boxplot()+labs(title="Administrative Pages and Revenue",x="Revenue(0 = No Purchase, 1 = Purchase)",y="Administrative Pages")+theme_minimal()
ggplot(data,aes(x=factor(Revenue),y=Administrative_Duration))+geom_boxplot()+labs(title="Administrative Duration and Revenue",x="Revenue (0 = No Purchase, 1 = Purchase)",y="Administrative Duration")+theme_minimal()
ggplot(data,aes(x=factor(Revenue),y=Informational))+geom_boxplot()+labs(title="Informational Pages and Revenue",x="Revenue (0 = No Purchase, 1 = Purchase)",y="Informational Pages")+theme_minimal()
ggplot(data,aes(x=factor(Revenue),y=Informational_Duration))+geom_boxplot()+labs(title="Informational Duration and Revenue",x="Revenue (0 = No Purchase, 1 = Purchase)",y="Informational Duration")+theme_minimal()
ggplot(data,aes(x=factor(Revenue),y=ProductRelated))+geom_boxplot()+labs(title="Product Related Pages and Revenue",x="Revenue (0 = No Purchase, 1 = Purchase)",y="Product Related Pages")+theme_minimal()
ggplot(data,aes(x=factor(Revenue),y=ProductRelated_Duration))+geom_boxplot()+labs(title="Product Related Duration and Revenue",x="Revenue (0 = No Purchase, 1 = Purchase)",y="Product Related Duraiton")+theme_minimal()
ggplot(data,aes(x=factor(Revenue),y=BounceRates))+geom_boxplot()+labs(title="Bounce Rates and Revenue",x="Revenue (0 = No Purchase, 1 = Purchase)",y="Bounce Rates")+theme_minimal()
ggplot(data,aes(x=factor(Revenue),y=ExitRates))+geom_boxplot()+labs(title="Exit Rates and Revenue",x="Revenue (0 = No Purchase, 1 = Purchase)",y="Exit Rates")+theme_minimal()
ggplot(data,aes(x=factor(Revenue),y=SpecialDay))+geom_boxplot()+labs(title="Special Day and Revenue",x="Revenue (0 = No Purchase, 1 = Purchase)",y="Special Day")+theme_minimal()
ggplot(data,aes(x=factor(Revenue),y=PageValues))+geom_boxplot()+labs(title="Page Value and Revenue",x="Revenue (0 = No Purchase, 1 = Purchase)",y="Page Value")+theme_minimal()
#for the categorical predictors we need to find the mean revenue for each category in order to plot the graphs, this is because we have coded Revenue to be a numeric value of 0 or 1, displayed using columns (like a bar chart)
month_revenue<-aggregate(Revenue~Month,data,FUN=mean)
ggplot(month_revenue,aes(x=Month,y=Revenue))+geom_col()+labs(title="Month and Revenue",x="Month",y="Purchase Rate")+theme_minimal()
opsys_revenue<-aggregate(Revenue~OperatingSystems,data,FUN=mean)
ggplot(opsys_revenue,aes(x=OperatingSystems,y=Revenue))+geom_col()+labs(title="Operating Systems and Revenue",x="Operating Systems",y="Purchase Rate")+theme_minimal()
browser_revenue<-aggregate(Revenue~Browser,data,FUN=mean)
ggplot(browser_revenue,aes(x=Browser,y=Revenue))+geom_col()+labs(title="Browser and Revenue",x="Browser",y="Purchase Rate")+theme_minimal()
region_revenue<-aggregate(Revenue~Region,data,FUN=mean)
ggplot(region_revenue,aes(x=Region,y=Revenue))+geom_col()+labs(title="Region and Revenue",x="Region",y="Purchase Rate")+theme_minimal()
traffic_revenue<-aggregate(Revenue~TrafficType,data,FUN=mean)
ggplot(traffic_revenue,aes(x=TrafficType,y=Revenue))+geom_col()+labs(title="Traffic Type and Revenue",x="Traffic Type",y="Purchase Rate")+theme_minimal()
visitor_revenue<-aggregate(Revenue~VisitorType,data,FUN=mean)
ggplot(visitor_revenue,aes(x=VisitorType,y=Revenue))+geom_col()+labs(title="Visitor Type and Revenue",x="Visitor Type",y="Purchase Rate")+theme_minimal()
weekend_revenue<-aggregate(Revenue~Weekend,data,FUN=mean)
ggplot(weekend_revenue,aes(x=Weekend,y=Revenue))+geom_col()+labs(title="Weekend and Revenue",x="Weekend",y="Purchase Rate")+theme_minimal()
#overall for the plots - can see that revenue is closely influenced by page values (average value of pages visited by the customer before completing a transaction), including this predictor may lead to models appearing more accurate than they truly are at predicting purchases based upon browsing behaviour. May exclude this variable, see how it impacts the accuracy of classification models over the next sections

#split the data into training and testing classes (select 70% of the data for training, 30% is then used for testing)
train_yes_rev<-sample(which(data$Revenue=="1"),size=floor(0.7*sum(data$Revenue=="1"))) #keep the training data proportional to the proportions of responses found in the original dataset for the outcome of revenue (True or False)
train_no_rev<-sample(which(data$Revenue=="0"),size=floor(0.7*sum(data$Revenue=="0")))
train<-c(train_no_rev,train_yes_rev) #combine to make the training data
train_data<-data[train,] #create training data
test_data<-data[-train,] #create test data
prop.table(table(train_data$Revenue)) #check that the proportions of 'true' and 'false' outcomes for revenue in the training data is the same as the proportions seen in the original dataset
prop.table(table(train_data$Revenue)) #check the proportions for the test data set
#removing the TrafficType category in order to carry out cross-validation for the GLM due to some categories having very low observation frequencies thus making it near impossible to have the same number of categories seen in the test and train data - means cross-validation couldn't be completed unless this predictor was removed first
train_data$TrafficType<-NULL
test_data$TrafficType<-NULL
#must take into account that this is a limitation for fitted models that do not include this factor as this predictor may have had useful predictive information that the final model does not capture


#generalised linear model fit (linear regression model) - using stepwise selection for variables to include in the optimal model
glm_null<-glm(Revenue~1,data=train_data,family=binomial)
glm_full<-glm(Revenue~.,data=train_data,family=binomial)
glm_step<-step(glm_null,scope=list(lower=glm_null,upper=glm_full),direction="both",trace=1)
summary(glm_step) #tells us the coefficients of each variable included in the optimal model, negative coefficient means it decreases the likelihood of a purchase being made, positive means it increases the likelihood of a purchase being made
AIC(glm_step) #shows the AIC of the optimal model found by stepwise selection
#fit the model type using 5 fold cross validation, using the train data to fit the model and then the test data to test the selected model, the model is fit on 9 of the 10 folds, the singlular fold left out is then used to validate the model
k<-5
folds<-integer(nrow(train_data))
for(i in c(0,1)){
  rows<-which(train_data$Revenue==i)
  folds[rows]<-sample(rep(1:k,length.out=length(rows)))}
cv_prob<-rep(NA,nrow(train_data))
for(k in 1:k){
  fold_train<-train_data[folds !=k,]
  fold_test<-train_data[folds == k,]
  glm_full<-glm(Revenue~.,data=fold_train,family=binomial)
  glm_null<-glm(Revenue~1,data=fold_train,family=binomial)
  glm_cv<-step(glm_null,scope=list(lower=glm_null,upper=glm_full),direction="both",trace=0)
  cv_prob[folds == k]<-predict(glm_cv,newdata=fold_test,type="response")}
summary(glm_step)
cv_pred<-ifelse(cv_prob>0.5,1,0)
cv_cm<-table(Predicted=factor(cv_pred,levels=c(0,1)),Actual=factor(train_data$Revenue,levels=c(0,1)))
cv_cm
#calculate the performance measures
TP<-cv_cm["1","1"] #true positive value
TN<-cv_cm["0","0"] #true negative value
FP<-cv_cm["1","0"] #false positive value
FN<-cv_cm["0","1"] #false negative value
cv_accuracy<-(TP+TN)/sum(cv_cm) #seen to get value of 87.95% which is greater than the baseline
cv_precision<-TP/(TP+FP)
cv_recall<-TP/(TP+FN)
cv_specificity<-TN/(TN+FP)
cv_F1<-2*cv_precision*cv_recall/(cv_precision+cv_recall)

cv_ROC<-roc(train_data$Revenue,cv_prob,levels=c(0,1),direction="<")
plot(cv_ROC,main="5-Fold Cross-Validation ROC Curve")
cv_auc<-auc(cv_ROC)

#use the test data on the selected model
glm_prob<-predict(glm_step,newdata=test_data,type="response")
glm_pred<-ifelse(glm_prob>0.5,1,0)
glm_cm<-table(Predicted=factor(glm_pred,levels=c(0,1)),Actual=factor(test_data$Revenue,levels=c(0,1)))
glm_cm
#calculate performance measures for the model using the test set, use this as main measure of model performance (not entire dataset)
TP<-glm_cm["1","1"] #true positive value
TN<-glm_cm["0","0"] #true negative value
FP<-glm_cm["1","0"] #false positive value
FN<-glm_cm["0","1"] #false negative value
glm_accuracy<-(TP+TN)/sum(glm_cm) #seen to get value of 88.41% which is approximately the same level of accuracy as the cross validated results suggesting that the model is good at predicting purchase outcome on data it has not seen before (data that is was not trained on)
glm_precision<-TP/(TP+FP)
glm_recall<-TP/(TP+FN)
glm_specificity<-TN/(TN+FP)
glm_F1<-2*glm_precision*glm_recall/(glm_precision+glm_recall)
#ROC curve for the model when test data is used
glm_ROC<-roc(test_data$Revenue,glm_prob,levels=c(0,1),direction="<")
plot(glm_ROC,main="ROC Curve - Logistic Regression")
glm_auc<-auc(glm_ROC)
glm_auc

#comparison of cross-validation and test set performance
results<-data.frame(Method=c("5-Fold Cross-Validation","Test Data"),
                    Accuracy=c(cv_accuracy,glm_accuracy),
                    Precision=c(cv_precision,glm_precision),
                    Recall=c(cv_recall,glm_recall),
                    Specificity=c(cv_specificity,glm_specificity),
                    F1=c(cv_F1,glm_F1),
                    AUC=c(as.numeric(cv_auc),as.numeric(glm_auc)))
results
#The results show that the model generalises well to unseen data and has good ability to distinguish between purchasing and non-purchasing sessions. However, it can also be seen that the model is better at identifying non-purchases than purchases (may be due to the class imbalance in the original data set)
#accuracy 88% - model correctly classifies 88% of shopping sessions, same value for both cross-validation and test data suggests overall classification performance is consistent but this measure alone can be misleading due to the class imbalance of purchasing and non-purchasing sessiions
#precision approx 74-77% - when model predicts session results in a purchase, it is correct around 75% of the time suggesting positive predictions are reasonably reliable
#recall approx 36-39% - one of the models main weaknesses as it only identifies around 40% of actual purchases made thus missing approx 60% of purchases
#specificity approx 97-98% - model correctly identifies approx 98% of visitors who do not make a purchase indicating the model is especially effective at recognising non-purchasing sessions (may be influenced by the class imabalance in the data set)
#F1 approx 49-51% - shows the balance between precision and recall, indicates moderate performance with the relatively low recall reducing the overall score
#AUC approx 0.89 - indicates the model has good ability to distinguish purchasing sessions from non-purchasing sessions across different classification thresholds, strong similarity of AUC score across cross-validation and test AUC is a good sign
