## Elephants

Elephants_in_Zimbabwe[2, ]$Lon. <- "28.3E"
Elephants_in_Zimbabwe[2, ]$Lon.


test_data <- Zimbabwe_Weather_Data

test_data[, 10] <- test_data[, 9]

# Max precip
max_precip <- numeric(24)

for (j in 1:24){
  max_precip[j] <- max(Zimbabwe_Weather_Data[(1*j), 9], 
                       Zimbabwe_Weather_Data[(2*j), 9], 
                       Zimbabwe_Weather_Data[(3*j), 9], 
                       Zimbabwe_Weather_Data[(4*j), 9], 
                       Zimbabwe_Weather_Data[(5*j), 9], 
                       Zimbabwe_Weather_Data[(6*j), 9], 
                       Zimbabwe_Weather_Data[(7*j), 9], 
                       Zimbabwe_Weather_Data[(8*j), 9], 
                       Zimbabwe_Weather_Data[(9*j), 9], 
                       Zimbabwe_Weather_Data[(10*j), 9], 
                       Zimbabwe_Weather_Data[(11*j), 9], 
                       Zimbabwe_Weather_Data[(12*j), 9])
}

max_precip

# Min precip
min_precip <- numeric(24)

for (j in 1:24){
  min_precip[j] <- min(Zimbabwe_Weather_Data[(1*j), 9], 
                       Zimbabwe_Weather_Data[(2*j), 9], 
                       Zimbabwe_Weather_Data[(3*j), 9], 
                       Zimbabwe_Weather_Data[(4*j), 9], 
                       Zimbabwe_Weather_Data[(5*j), 9], 
                       Zimbabwe_Weather_Data[(6*j), 9], 
                       Zimbabwe_Weather_Data[(7*j), 9], 
                       Zimbabwe_Weather_Data[(8*j), 9], 
                       Zimbabwe_Weather_Data[(9*j), 9], 
                       Zimbabwe_Weather_Data[(10*j), 9], 
                       Zimbabwe_Weather_Data[(11*j), 9], 
                       Zimbabwe_Weather_Data[(12*j), 9])
}

min_precip


# Max temp
max_temp <- numeric(24)

for (j in 1:24){
  max_temp[j] <- max(Zimbabwe_Weather_Data[(1*j), 5], 
                     Zimbabwe_Weather_Data[(2*j), 5], 
                     Zimbabwe_Weather_Data[(3*j), 5], 
                     Zimbabwe_Weather_Data[(4*j), 5], 
                     Zimbabwe_Weather_Data[(5*j), 5], 
                     Zimbabwe_Weather_Data[(6*j), 5], 
                     Zimbabwe_Weather_Data[(7*j), 5], 
                     Zimbabwe_Weather_Data[(8*j), 5], 
                     Zimbabwe_Weather_Data[(9*j), 5], 
                     Zimbabwe_Weather_Data[(10*j), 5], 
                     Zimbabwe_Weather_Data[(11*j), 5], 
                     Zimbabwe_Weather_Data[(12*j), 5])
}

max_temp


# Min Temp
min_temp <- numeric(24)

for (j in 1:24){
  min_temp[j] <- min(Zimbabwe_Weather_Data[(1*j), 6], 
                     Zimbabwe_Weather_Data[(2*j), 6], 
                     Zimbabwe_Weather_Data[(3*j), 6], 
                     Zimbabwe_Weather_Data[(4*j), 6], 
                     Zimbabwe_Weather_Data[(5*j), 6], 
                     Zimbabwe_Weather_Data[(6*j), 6], 
                     Zimbabwe_Weather_Data[(7*j), 6], 
                     Zimbabwe_Weather_Data[(8*j), 6], 
                     Zimbabwe_Weather_Data[(9*j), 6], 
                     Zimbabwe_Weather_Data[(10*j), 6], 
                     Zimbabwe_Weather_Data[(11*j), 6], 
                     Zimbabwe_Weather_Data[(12*j), 6])
}

min_temp

Yearly_aver <- data.frame(Year = c(1993:2016), 
                          Max_Temperature = max_temp, 
                          Min_Temperature = min_temp, 
                          Max_Precipitation = max_precip, 
                          Min_Precipitation = min_precip)



# Removing Columns
ordered_elephant <- ordered_elephant[, -1]
ordered_elephant <- ordered_elephant[, -6]


add_data <- data.frame(Year = 0, 
                       Max_Temperature = 0, 
                       Min_Temperature = 0, 
                       Max_Precipitation = 0, 
                       Min_Precipitation = 0)

##################

for (i in 1:24){
  k <- sum(ordered_elephant[, 4] == years[i], na.rm = TRUE)
  if(k > 0){
    for (j in 1:k) {
      add_data <- rbind(add_data, Yearly_aver[i, ])
    }
  }
}


#Removing row of 0's and year column
add_data <- add_data[-1, ]
add_data_no_years <- add_data[, -1]

elephants <- cbind(ordered_elephant, add_data_no_years)

#remove rows with NA
elephants <- na.omit(elephants)


elephants <- elephants[, -c(1,2, 3, 6, 7, 9, 10)]



# Machine Learning
install.packages("randomForest")
library(randomForest)

train <- sample(1:nrow(elephants), 4 * nrow(elephants) / 5)
# 20/80 split
test <- train
train_data <-elephants[train, ]
test_data <- elephants[test, ]

rf <- randomForest(Estimate ~ .,
                   data = train_data,
                   ntree = 1000)
# Predictions
preds_rf <- predict(rf, test_data)
# MSE
mse_rf <- mean((test_data$Estimate - preds_rf)^2)
mse_rf


plot(test_data$Estimate, preds_rf,
     xlab = "Actual", ylab = "Predicted")
abline(a = 0, b = 1, col = "pink", lw = 2)



install.packages("CRAN")
install.packages("caret")
library(caret)

rf_caret<-train(Estimate ~.,
                data=train_data,
                method = "rf",
                trControl = trainControl(method = "cv"))

preds_rf_caret <- predict(rf_caret, test_data)

mse_rf_caret <- mean((test_data$Estimate - preds_rf_caret)^2)

plot(test_data$Estimate, preds_rf_caret,
     xlab = "Actual", ylab = "Predicted")
abline(a = 0, b = 1, col = "violet", lw = 2)


#function to predict based on input data
elephant_predict <- function(data){
  round(predict(rf_caret, data), digits = 0)
}

