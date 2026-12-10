#analysis of Online Shopping Data to create models to predict outcome of a purchase being made for an individual shopping session (observation)
#outcome variable: Revenue
#predictor variables: are 17 in the entire dataset, with 1 being excluded during model fitting and testing (Traffic Type), there are 10 numerical variables and 6 categorical variables used
#software version - script created and run using: "R version 4.4.2 (2024-10-31 ucrt)", packages: randomForest_4.7-1.2 , pROC_1.19.0.1 , tree_1.0-45 , leaps_3.2 , ggplot2_4.0.5 , keras3_1.5.1 , reticulate_1.46.0
#if a package is missing, install it once by typing: e.g. install.packages("leaps") for the leaps package or install.packages("ggplot2") for the ggplot2 package
#before running, put the online shopping csv into your working directory
#you will also need to have Git downloaded on your device to run the first line of code, necessary for the neural network model to work


#used for the neural network classification model
Sys.which("git")
library(reticulate)
install_python(version="3.11.8") 
library(keras3) #package used for neural network model
install_keras(backend="tensorflow") #backend needed to run the neural network model

library(ggplot2) #package loaded to help display plots later on
library(leaps) #package loaded for carrying out best subset selection
library(tree) #package used for constructing classification and regression trees
library(pROC) #package used for ROC curves
library(randomForest) #package used for fitting a random forest classification model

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


#fit a decision tree using cross-validation and pruning, fit on the training data and tested using the test data
train_data$Revenue<-factor(train_data$Revenue,levels=c(0,1)) #convert Revenue to a factor with levels 0 (no purchase) and 1 (purchase) for classification 
test_data$Revenue<-factor(test_data$Revenue,levels=c(0,1))
tree_fit<-tree(Revenue~.,data=train_data) #fits the classification tree using the training data
summary(tree_fit) #summarises the decision tree, includes variables used, the number of terminal nodes, and the training error
plot(tree_fit) #plot the decision tree
text(tree_fit,pretty=0) #see which variables are used to split the observations ans how the tree classifies each session (purchase vs non-purchase)
tree_cv<-cv.tree(tree_fit,FUN=prune.misclass) #use cross validation to determine the optimal tree size
tree_cv #shows the number of terminal nodes and corresponding classification
plot(tree_cv$size,tree_cv$dev,type="b",xlab="Number of Terminal Nodes",ylab="Cross-Validation Classification Error") #see the number of terminal nodes associated with the lowest cross-validation classification error
#need to now prune this decision tree
best_size<-tree_cv$size[which.min(tree_cv$dev)] #gives us the optimal number of terminal nodes (found to be 6)
tree_pruned<-prune.misclass(tree_fit,best=best_size) #prune the decision tree using the best number of terminal nodes identified above (6 terminal nodes)
summary(tree_pruned)
plot(tree_pruned) #plots the pruned decision tree, can compare to previous decision tree resulting from no cross validation (not optimal number of terminal nodes)
text(tree_pruned,pretty=0) #adds names for each branch and the split used
#need to test the pruned tree by applying the test data
tree_pred<-predict(tree_pruned,newdata=test_data,type="class")
tree_cm<-table(Predicted=tree_pred,Actual=test_data$Revenue) #produces a confusion matrix
tree_cm #displays the confusion matrix
#find the performance measures of this tree from the test data fitting
TP<-tree_cm["1","1"]
TN<-tree_cm["0","0"]
FP<-tree_cm["1","0"]
FN<-tree_cm["0","1"]
tree_accuracy<-(TP+TN)/sum(tree_cm)
tree_precision<-TP/(TP+FP)
tree_recall<-TP/(TP+FN)
tree_specificity<-TN/(TN+FP)
tree_F1<-2*tree_precision*tree_recall/(tree_precision+tree_recall)
#find the AUC of the decision tree - for this we need the predicted probabilities instead of the predicted classifications
tree_prob<-predict(tree_pruned,newdata=test_data,type="vector")[,"1"]
tree_ROC<-roc(test_data$Revenue,tree_prob,levels=c("0","1"),direction="<")
plot(tree_ROC,main="Decision Tree Test ROC Curve")
tree_AUC<-auc(tree_ROC)
tree_AUC

#compare the decision tree analysis to that of the GLM in the previous classification model, all from the test data
results<-data.frame(Method=c("GLM","Decision Tree"),
                    Accuracy=c(glm_accuracy,tree_accuracy),
                    Precision=c(glm_precision,tree_precision),
                    Recall=c(glm_recall,tree_recall),
                    Specificity=c(glm_specificity,tree_specificity),
                    F1=c(glm_F1,tree_F1),
                    AUC=c(glm_auc,tree_AUC))


results
#results found that the decision tree has a slightly improved accuracy of 89.70% compared to the GLMs 88.41% accuracy - means that
#precision of the decision tree model is almost 10% higher than the precision for the GLM (77% against 68%) - this indicates that the logistic regression model was more reliable when predicting that a shopping session would result in a purchase
#recall of the decision tree model is considerably lower (36% vs 62%) - this indicates that the decision tree model identifies a greater proportion of actual purchases than the GLM
#F1 score of the decision tree model is higher than the logistic regression model (0.653 vs 0.489) - indicates that the decision tree provides a better balance between precision and recall
#specificity was slightly lower for the decision tree model (95% vs 98%) - indicates that it incorrectly classified more non-purchasing sessions as purchases (not a significant difference though)
#AUC of the decision tree was higher than the AUC of the logistic regression model - indicates that although both models are good at distinguishing between purchasing and non-purchasing sessions, the decision tree is marginally better at doing so
#overall: the decision tree appears to be the strongest model so far for predicting purchasing behaviour (decision tree's higher recall and F1 score suggest it's more effective at identifying customers who actually make a purchase which is particularly relevant to the research question at hand)


#fit random forest - improvement on the decision tree classification model
rf_fit<-randomForest(Revenue~.,data=train_data,ntree=500,importance=TRUE) #fits the random forest using the training data, random forest with 500 trees, number of predictors considered at each branch (approximately the square root of the total number of predictors)
rf_fit #shows a summary of the random forest model
importance(rf_fit) #examines the importance of each variable
varImpPlot(rf_fit) #plots the variable importance, tells us which variables are the most influential when predicting whether a session will result in a purchase
#predict the outcome using the test data (on the model)
rf_pred<-predict(rf_fit,newdata=test_data,type="class")
rf_cm<-table(Predicted=rf_pred,Actual=test_data$Revenue)
rf_cm
#calculate the performance measures of the random forest on the test data
TP<-rf_cm["1","1"]
TN<-rf_cm["0","0"]
FP<-rf_cm["1","0"]
FN<-rf_cm["0","1"]
rf_accuracy<-(TP+TN)/sum(rf_cm)
rf_precision<-TP/(TP+FP)
rf_recall<-TP/(TP+FN)
rf_specificity<-TN/(TN+FP)
rf_F1<-2*rf_precision*rf_recall/(rf_precision+rf_recall)
rf_prob<-predict(rf_fit,newdata=test_data,type="prob")[,"1"]
rf_ROC<-roc(test_data$Revenue,rf_prob,levels=c("0","1"),direction="<")
plot(rf_ROC,main="Random Forest Test ROC Curve")
rf_AUC<-auc(rf_ROC)
rf_AUC
#compare to our previous models (decision tree and logistic regression model)
results<-data.frame(Method=c("GLM","Decision Tree","Random Forest"),
                    Accuracy=c(glm_accuracy,tree_accuracy,rf_accuracy),
                    Precision=c(glm_precision,tree_precision,rf_precision),
                    Recall=c(glm_recall,tree_recall,rf_recall),
                    Specificity=c(glm_specificity,tree_specificity,rf_specificity),
                    F1=c(glm_F1,tree_F1,rf_F1),
                    AUC=c(glm_auc,tree_AUC,rf_AUC))
results
#accuracy - the same value as that seen for the decision tree model (89.70%)
#precision - higher than that of the decision tree but still lower than that of the GLM (logistic regression model)
#recall - lower than the recall for the decision tree but higher than that of the GLM
#specificity - lower than the GLM but marginally higher than the decision tree recall score
#F1 - slightly lower than the decision tree F1 score but higher than that of the GLM
#AUC - random forest has the highest AUC value 0f 0.9254 compared to GLM 0.8932 and decision tree 0.9027 (important element as it indicates the model has the strongest overall ability to distinguish between purchasing and non-purchasing sessions over different classification thresholds)


#fit a nerual network classification model
train_data$Revenue<-as.numeric(as.character(train_data$Revenue)) #preparing the target variable so that it is numeric (0 and 1)
test_data$Revenue<-as.numeric(as.character(test_data$Revenue))
x_train<-model.matrix(Revenue~.,data=train_data)[,-1] #creates the predictor matrices
x_test<-model.matrix(Revenue~.,data=test_data)[,-1]
y_train<-train_data$Revenue
y_test<-test_data$Revenue
x_train<-scale(x_train) #standardise the predictors using the training data
train_center<-attr(x_train,"scaled:center")
train_scale<-attr(x_train,"scaled:scale")
x_test<-scale(x_test,center=train_center,scale=train_scale)
#need to replace any non-infinite values if there are any
x_train[!is.finite(x_train)]<-0
x_test[!is.finite(x_test)]<-0
idx0<-which(y_train==0)  #need to create a stratified training/validation split
idx1<-which(y_train==1)
train_idx<-c(sample(idx0,floor(0.8*length(idx0))),sample(idx1,floor(0.8*length(idx1))))
val_idx<-setdiff(seq_along(y_train),train_idx)
x_fit<-x_train[train_idx, ,drop=FALSE]
y_fit<-y_train[train_idx]
x_val<-x_train[val_idx, ,drop=FALSE]
y_val<-y_train[val_idx]
#check the class distributions and calculate class weights
table(y_fit)
table(y_val)
n0<-sum(y_fit==0)
n1<-sum(y_fit==1)
class_weights<-list("0"=1,"1"=n0/n1)
#build the neural network
modelnn<-keras_model_sequential()
modelnn<-layer_dense(modelnn,units=32,activation="relu",input_shape=ncol(x_fit)) #this is the first hidden layer of the neural network model
modelnn<-layer_dropout(modelnn,rate=0.3) 
modelnn<-layer_dense(modelnn,units=16,activation="relu") #this is the second hidden layer of the neural network model
modelnn<-layer_dropout(modelnn,rate=0.2)
modelnn<-layer_dense(modelnn,units=1,activation="sigmoid") #this is the output layer of the neural network
#compile the model
compile(modelnn,loss="binary_crossentropy",optimizer=optimizer_adam(learning_rate=0.001),metrics=c("accuracy"))
#early stop to reduce overfitting
early_stop<-callback_early_stopping(monitor="val_loss",patience=5,restore_best_weights=TRUE)
#train the model using the training data
history<-fit(modelnn,x_fit,y_fit,epochs=50,batch_size=128,validation_data=list(x_val,y_val),class_weight=class_weights,callbacks=list(early_stop)) #this fits the model using the training data, the model goes through training 50 times, it processes 128 observations each time
plot(history)
#predict on the test data and calculate the performance measures
nn_prob<-predict(modelnn,x_test)
summary(as.vector(nn_prob))
nn_pred<-ifelse(nn_prob>0.5,1,0) #predicts a probability of purchase, this classifies a probability above 0.5 as a purchase
nn_cm<-table(Predicted=factor(nn_pred,level=c(0,1)),Actual=factor(y_test,levels=c(0,1)))
print(nn_cm)
TP<-nn_cm["1","1"]
TN<-nn_cm["0","0"]
FP<-nn_cm["1","0"]
FN<-nn_cm["0","1"]
nn_accuracy<-(TP+TN)/sum(nn_cm)
nn_precision<-TP/(TP+FP)
nn_recall<-TP/(TP+FN)
nn_specificity<-TN/(TN+FP)
nn_F1<-2*nn_precision*nn_recall/(nn_precision+nn_recall)
nn_ROC<-roc(y_test,as.vector(nn_prob),levels=c(0,1),direction="<")
plot(nn_ROC,main="Neural Network Test ROC Curve")
nn_AUC<-auc(nn_ROC)
nn_AUC
#add to the table comparing the results of all models
results<-data.frame(Method=c("GLM","Decision Tree","Random Forest","Nerual Network"),
                    Accuracy=c(glm_accuracy,tree_accuracy,rf_accuracy,nn_accuracy),
                    Precision=c(glm_precision,tree_precision,rf_precision,nn_precision),
                    Recall=c(glm_recall,tree_recall,rf_recall,nn_recall),
                    Specificity=c(glm_specificity,tree_specificity,rf_specificity,nn_specificity),
                    F1=c(glm_F1,tree_F1,rf_F1,nn_F1),
                    AUC=c(glm_auc,tree_AUC,rf_AUC,nn_AUC))
results
#accuracy - seen to be lower than the baseline level which is not ideal
#precision - the lowest of all the models, tells us the predictions are not very reliable
#recall - the highest of all the models , best model for finding the purchasing sessions but need to consider the fact that almost half of purchasing sessions identified were not actual purchases
#specificity - the lowest out of all the models
#F1 - lies inbetween the other models, higher than GLM but lower than random forest and decision tree models
#AUC - the 2nd highest, tells us the model has a strong overall ability to distinguish between purchasing and non-purchasing sessions)

