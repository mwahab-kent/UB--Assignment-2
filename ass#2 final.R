library(readr)
UniversalBank <- read_csv("Assignment 2/UniversalBank.csv")
View(UniversalBank)
UniversalBankDF<- UniversalBank[-c(1,5)] 
UniversalBankDF$Education<- as.factor(UniversalBankDF$Education) 
Education_Dummy<- model.matrix(~ Education -1,UniversalBankDF)
UniversalBankDF<- cbind(UniversalBankDF,Education_Dummy)
UniversalBankDF<- subset(UniversalBankDF,select = -c(Education))
summary(UniversalBankDF)
UB_z_normalized<-preProcess(UniversalBankDF[-7],method=c("range"))
UniversalBankDF_normalized=predict(UB_z_normalized,UniversalBankDF[-7])
UB_DF <-cbind( UniversalBankDF_normalized,
              `Personal Loan`=UniversalBankDF$`Personal Loan`) # Final data 
#Partition data Train=0.6,Valid=0.4
set.seed(123)
Train_index<-createDataPartition(UB_DF$`Personal Loan`,p=0.6,list = FALSE)
traindf_norm <- UB_DF[Train_index, ]
validdf_norm <-UB_DF[-Train_index, ]
View(traindf_norm)
#Separate Predictors and Targets or Labels
TrainPred_x <- traindf_norm [ ,-14] 
trainlabels_y <- traindf_norm$`Personal Loan` #target
valid_predictor_x <- validdf_norm[ ,-14]
validlabes_y<- validdf_norm$`Personal Loan`
# predict KNN with k=1
knnpredict.k1<- knn(train = TrainPred_x, test = valid_predictor_x,
                    cl=trainlabels_y, k= 1)
confusionMatrix(knnpredict.k1, as.factor(validlabes_y))

#best k
set.seed(123)
k_values<- seq(1,35,2)
accuracy<- c()
for (k in k_values) {
  pred_model<-knn(train = TrainPred_x, test = valid_predictor_x,
                  cl=trainlabels_y, k= k)
  confusion_mat<- confusionMatrix (pred_model,as.factor(validlabes_y))
  accuracy<- c(accuracy, confusion_mat$overall['Accuracy'])
}
results<-data.frame(k=k_values, Accuracy=round(accuracy, 5))
print(results)
best_k<- results$k[which.max(results$Accuracy)]
print(best_k)
best_accuracy<- max(results$Accuracy)
print(best_accuracy)
CrossTable (x=validlabes_y,y=pred_model,prop.chisq = FALSE)

#predict for new constumer
new_DF<-data.frame(
  Age=40,
  Experience=10,
  Income=84,
  Family=2,
  CCAvg=2,
  MOrtgage=0,
  SecuritiesAccount=0,
  CDAccount=0,
  Online=1,
  Creditcard=1,
  Education_1=0,
  Education_2=1,
  Education_3=0
  )
knn.predict_model<- knn(train=TrainPred_x,test= new_DF,
                         cl=trainlabels_y,k=1)



