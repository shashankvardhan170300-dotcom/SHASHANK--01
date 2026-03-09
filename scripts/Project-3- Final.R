##---------------------------Project - 3 : Consumer Segmentation Analytics--------------------------------------------------
#      CSDA 6010 Data Analytics Practicum, Fall 2024 
#      Project - 3 : Consumer Segmentation Analytics
#      NARAYANDAS SHASHANK VARDHAN - Student id : 4231128

#Loading required packages
library(readr)       
library(dplyr)        
library(ggplot2)      
library(corrplot)     
library(caret)        
library(stats)
#------------------Data Exploration--------------------------
#Loading the dataset
consumer_data<- read_csv("Consumer.csv")
consumer_CSA<- as.data.frame(consumer_data)
colnames(consumer_CSA)
# Renaming variables in consumer_CSA dataset
consumer_CSA <- consumer_CSA %>% rename(MemberId=`Member id`, SEClass=SEC, DietType=FEH, SEX=SEX, AGE=AGE, EDULevel=EDU, FamilySize=HS, 
ChildCount=CHILD, TVAccess=CS, AffluenceIndex=`Affluence Index`, NoofBrands=`No. of Brands`, BrandRuns=`Brand Runs`,TotalVolume=`Total Volume`,
NoofTrans=`No. of  Trans`, Value=Value, TransPERBrandRuns=`Trans / Brand Runs`,VOLPERTran=`Vol/Tran`, AvgPrice=`Avg. Price`, PurVolNoPromo=`Pur Vol No Promo - %`, 
PurVolPromo6=`Pur Vol Promo 6 %`, PurVolOtherPromo=`Pur Vol Other Promo %`, BrCd57_144=`Br. Cd. 57, 144`, BrCd55=`Br. Cd. 55`, BrCd272=`Br. Cd. 272`, 
BrCd286=`Br. Cd. 286`, BrCd24=`Br. Cd. 24`, BrCd481=`Br. Cd. 481`,BrCd352=`Br. Cd. 352`, BrCd5=`Br. Cd. 5`, Others999=`Others 999`,PrCat1=`Pr Cat 1`, 
PrCat2=`Pr Cat 2`, PrCat3=`Pr Cat 3`, PrCat4=`Pr Cat 4`, PropCat5=`PropCat 5`, PropCat6=`PropCat 6`, PropCat7=`PropCat 7`, PropCat8=`PropCat 8`, 
PropCat9=`PropCat 9`, PropCat10=`PropCat 10`,PropCat11=`PropCat 11`, PropCat12=`PropCat 12`, PropCat13=`PropCat 13`, PropCat14=`PropCat 14`, PropCat15=`PropCat 15`)
#column names of the dataset
colnames(consumer_CSA)
#Dimensions of the data
dim(consumer_CSA)
#Top rows of the data
head(consumer_CSA)
#The data types of the variables in the data set
str(consumer_CSA)
# The numerical data in the data set
num_data_CSA <- consumer_CSA %>%
  select_if(is.numeric)
head(num_data_CSA)
#checking the missing values in the data set
colSums(is.na(consumer_CSA))
#checking for zeros in the data set
colSums(consumer_CSA[c(1, 2, 5, 6, 7, 8, 9, 10, 12, 13,15, 16, 17, 19)] == 0)
#Satistical summary of the data
summary(consumer_CSA)
table(consumer_CSA$SEClass)
table(consumer_CSA$DietType)
table(consumer_CSA$MT)
table(consumer_CSA$SEX)
table(consumer_CSA$AGE)
table(consumer_CSA$EDULevel)
table(consumer_CSA$FamilySize)
table(consumer_CSA$ChildCount)
table(consumer_CSA$TVAccess)
table(consumer_CSA$AffluenceIndex)
#Variable Exploration Using Vizualization
barplot(table(consumer_CSA$SEClass), xlim = c(0,5),ylim=c(0,160), main=" SEClass Distribution", col="lightblue", xlab="SEClass (1=High, 4=Low)", ylab="Count")
barplot(table(consumer_CSA$DietType), main=" DietType Distribution", col="lightgreen", xlab="DietType (0=NotSpec, 1=Veg, 2=VegEggs, 3=NonVeg)", ylab="Count")
barplot(table(consumer_CSA$MT), main=" Mother Tongue Distribution", col="lightpink", xlab="Language Code (0-19)", ylab="Count")
barplot(table(consumer_CSA$SEX), main="Gender Distribution", col="lightcoral", xlab="SEX (0=NotSpec, 1=Male, 2=Female)", ylab="Count")
barplot(table(consumer_CSA$AGE), main="Age Distribution", col="plum", xlab="AGE (1=Young to 4=Elder)", ylab="Count")
barplot(table(consumer_CSA$EDULevel), main=" Education Level Distribution", col="paleturquoise", xlab="EDULevel (0=Min to 9=Max)", ylab="Count")
barplot(table(consumer_CSA$FamilySize), main=" Family Size Distribution", col="lightseagreen", xlab="Number of Family Members", ylab="Count")
barplot(table(consumer_CSA$ChildCount), main=" Child Count Distribution", col="lightsteelblue", xlab="Number of Children", ylab="Count")
barplot(table(consumer_CSA$TVAccess),main = "TV Access Distribution", col = "orange", xlab = "TVAccess (1=Available, 2=Not Available, 0=NotSpec)", 
        ylab = "Count",names.arg = c("NotSpec", "Available", "Not Available"))
barplot(table(consumer_CSA$AffluenceIndex), main=" Affluence Index Distribution", col="darkred", xlab="Number of Durable Goods", ylab="Count")

plot(density(consumer_CSA$TotalVolume), main="Total Volume Distribution", col="steelblue")
plot(density(consumer_CSA$Value), main="Purchase Value Distribution", col="darkorange")
plot(density(consumer_CSA$VOLPERTran), main="Volume per Transaction Distribution", col="forestgreen")
plot(density(consumer_CSA$AvgPrice), main="Average Price Distribution", col="firebrick")
plot(density(consumer_CSA$NoofBrands), main="Number of Brands Distribution", col="mediumpurple")
plot(density(consumer_CSA$BrandRuns), main="Brand Runs Distribution", col="saddlebrown")
plot(density(consumer_CSA$NoofTrans), main="Number of Transactions Distribution", col="hotpink")
plot(density(consumer_CSA$TransPERBrandRuns), main="Transactions per Brand Run Distribution", col="slategray")
#Creating Pie chart for Promotion distribution across dataset
promos <- c("No Promotion (91.3%)" = 0.9130,"Promotion Code 6 (5.4%)" = 0.0535,"Other Promotions (3.3%)" = 0.0334)
pie(promos,main="Distribution of Purchase Volume by Promotion Type",col=c("lightblue", "lightgreen", "pink"),
    labels=names(promos),cex=0.8,init.angle=90, border="white",radius=0.8)
#Creating Pie chart for Brands Codes distribution across dataset
brands <- c( "Br.Cd 57,144 (18.8%)" = 0.1884,"Br.Cd 55 (8.4%)" = 0.0835,"Br.Cd 272 (12.2%)" = 0.1223,
             "Br.Cd 286 (4.7%)" = 0.0473, "Br.Cd 24 (3.2%)" = 0.0316, "Br.Cd 481 (2.6%)" = 0.0259,
             "Others 999 (52.5%)" = 0.5251)
pie(brands,main="Distribution of Brand Codes across all transactions",col=c("coral", "yellow", "lightgreen", "lightblue", "blue", "darkblue", "pink"), 
    labels=names(brands), init.angle=90, border="white",radius=1) 

#------------------Data Segmentation Using Clustering--------------------------
colnames(consumer_CSA)
# selecting appropriate variables for clustering by creating seperate dataframes
# 1. Purchase Behaviour Variables Dataframe
purchase_behaviour_CSA_df <- consumer_CSA %>%
  select("NoofBrands", "BrandRuns", "TotalVolume", "NoofTrans", "Value", "TransPERBrandRuns", "VOLPERTran", "AvgPrice",
         "PurVolNoPromo", "PurVolPromo6", "PurVolOtherPromo","BrCd57_144", "BrCd55", "BrCd272", "BrCd286", 
         "BrCd24", "BrCd481","BrCd352", "BrCd5", "Others999",)
head(purchase_behaviour_CSA_df)

# 2. Basis of Purchase variables Dataframe
basis_purchase_CSA_df  <- consumer_CSA %>% 
  select("PrCat1", "PrCat2", "PrCat3", "PrCat4","PropCat5", "PropCat6", "PropCat7", "PropCat8",
         "PropCat9", "PropCat10", "PropCat11", "PropCat12", "PropCat13", "PropCat14", "PropCat15")
head(basis_purchase_CSA_df)

# 3. Combined Dataframe (both purchase behavior and basis of purchase variables)
combined_CSA_df <- cbind(purchase_behaviour_CSA_df, basis_purchase_CSA_df)
head(combined_CSA_df)

#------------------Clustering Model 1--------------------------
#------------------Clustering on Purchase Behavior Data -------
head(purchase_behaviour_CSA_df)
# Standardization of Purchase Behavior Data
scaled_behaviour_df <- scale(purchase_behaviour_CSA_df)
head(scaled_behaviour_df)
#Performing Elblow method for on data set for ideal k
wss <- function(data, k) {kmeans(data, centers = k, nstart = 10)$tot.withinss}
k_values <- 1:10
wss_values <- sapply(k_values, wss, data = scaled_behaviour_df)
# Elbow plot
plot(k_values, wss_values, type = "b",main = "Elbow Method for Purchase Behavior Clustering")
# Performing K-means clustering for the Purchase Behavior Data with k=3
set.seed(123)
behaviour_CSAclusters <- kmeans(scaled_behaviour_df, centers = 3, nstart = 25)
behaviour_CSAclusters$size
#The Purchase Behaviour cluster centers
behaviour_CSAclusters$centers

#------------------Clustering Model 2--------------------------
#------------------Clustering on Basis of Purchase Data -------
head(basis_purchase_CSA_df)
# Standardization of Basis of Purchase Data
scaled_basis_df <- scale(basis_purchase_CSA_df)
head(scaled_basis_df)
#Performing Elblow method for on data set for ideal k
wss <- function(data, k) {kmeans(data, centers = k, nstart = 10)$tot.withinss}
k_values <- 1:10
wss_values <- sapply(k_values, wss, data = scaled_basis_df)
# Elbow plot
plot(k_values, wss_values, type = "b", main = "Elbow Method for Basis of Purchase Clustering")
# Performing K-means clustering for the  Basis of Purchase Data with  k=3
set.seed(123)
basis_CSA_clusters <- kmeans(scaled_basis_df, centers = 3, nstart = 25)
basis_CSA_clusters$size
#cluster centers
basis_CSA_clusters$centers

#------------------Clustering Model 3--------------------------
#-----Clustering on Combined Data (purchase behavior and basis of purchase) ----
head(combined_CSA_df)
# Standardization of Combined data
scaled_combined_df <- scale(combined_CSA_df)
head(scaled_combined_df)
#Performing Elblow method for on data set for ideal k
wss <- function(data, k) {kmeans(data, centers = k, nstart = 10)$tot.withinss}
k_values <- 1:10
wss_values <- sapply(k_values, wss, data = scaled_combined_df)
# Elbow plot
plot(k_values, wss_values, type = "b", main = "Elbow Method for Combined Data Clustering")
# Performing K-means clustering for the Combined Data with  k=3
set.seed(123)
combined_CSA_clusters <- kmeans(scaled_combined_df, centers = 3, nstart = 25)
combined_CSA_clusters$size
#Combined Data cluster centers
combined_CSA_clusters$centers

# Assigning respective cluster numbers to the original dataset
consumer_CSA$cluster_No <- combined_CSA_clusters$cluster
#Adding new value concious column 
cluster_sizes <- table(combined_CSA_clusters$cluster)
cluster_size_per_obs <- cluster_sizes[combined_CSA_clusters$cluster]
consumer_CSA$value_conscious <- ifelse(cluster_size_per_obs == 74, 1, 0)                                       
table(consumer_CSA$value_conscious)
head(consumer_CSA[, c("cluster_No", "value_conscious")])
names(consumer_CSA)

#------------------Predictor Analysis--------------------------
# 1. Preparing data for classification and Regression Task
task_Varaiables_CSA_df <- consumer_CSA %>% select(SEClass, DietType, MT, SEX, AGE, EDULevel, 
                                                  FamilySize, ChildCount, TVAccess, AffluenceIndex, NoofBrands, NoofTrans, Value, BrandRuns, value_conscious)
names(task_Varaiables_CSA_df)
#correlation matrix
cor_matrix_CSA <- cor(task_Varaiables_CSA_df)
cor_matrix_CSA
# Visualize correlation matrix
library(corrplot)
corrplot(cor_matrix_CSA, method = "color", type = "upper", order = "hclust", 
         tl.col = "coral", tl.srt = 45, addCoef.col = "black",number.cex = 0.7, diag = FALSE)


#------------------Data Partitioning--------------------------
set.seed(123)
index_CSA <- sample(1:nrow(task_Varaiables_CSA_df), size = 0.7 * nrow(task_Varaiables_CSA_df))
train_CSA <- task_Varaiables_CSA_df[index_CSA, ]
test_CSA <- task_Varaiables_CSA_df[-index_CSA, ]
head(train_CSA)
head(test_CSA)
dim(train_CSA)
dim(test_CSA)
#------------------Model Fitting and Evaluation--------------------------
#Model 1. Classification task for classifying value conscious
# Logistic Regression Model for classifying Consumers as Value Conscious or not
lm_CSA_Classify_Model <- glm(value_conscious ~ SEClass + DietType + MT + SEX + AGE + EDULevel + 
                               FamilySize + ChildCount + TVAccess + AffluenceIndex, data = train_CSA,family = "binomial")
summary(lm_CSA_Classify_Model)
lm_CSA_Classify_Model_pred <- predict(lm_CSA_Classify_Model, test_CSA, type = "response")
class__predictions_CSA <- ifelse(lm_CSA_Classify_Model_pred > 0.5, 1, 0)
#Logistic Regression Model Performance
confusionMatrix(factor(class__predictions_CSA), factor(test_CSA$value_conscious), positive = "1")
#Model 2. Regression task for predicting brand runs
# Linear Regression model for predicting Consumers  Brand Runs
lr_CSA_predict_model <- lm( BrandRuns ~ SEClass + DietType + MT + SEX + AGE + EDULevel + 
                              FamilySize + ChildCount + TVAccess + AffluenceIndex + NoofBrands + NoofTrans + Value, 
                            data = train_CSA)
summary(lr_CSA_predict_model)
lr_CSA_predict_model_pred <- predict(lr_CSA_predict_model, test_CSA)
# Linear Regression model performance
Liner_Regression_Model_Performace <- data.frame(
  RMSE = sqrt(mean((predict(lr_CSA_predict_model, test_CSA) - test_CSA$BrandRuns)^2)),
  R2 = summary(lr_CSA_predict_model)$r.squared,
  MAE = mean(abs(predict(lr_CSA_predict_model, test_CSA) - test_CSA$BrandRuns))
)
Liner_Regression_Model_Performace



