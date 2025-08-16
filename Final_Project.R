# Final Project
#Austin, Emilio, Teddy, Luke


#Libraries for the code:
library("rpart")
library("rpart.plot")
library("tidyverse")
library("caret")
library("dplyr")
library("rpart")
library("rpart.plot")

#_____________________________________________________________________________
#Creating a Linear Regression Model

#This pulls our data into R
FDATA.df <- read.csv("C:/Users/quack/Downloads/Final Data Set for Project.csv", stringsAsFactors = FALSE)

#Makes sure ROUND is numeric
FDATA.df$ROUND <- as.numeric(FDATA.df$ROUND)

#Checks structure to see column headings
str(FDATA.df)

#This gets rid of certain columns that are not numeric
FDATA.df <- FDATA.df %>%
  dplyr::select(
    -CONF,
    -CONF.ID,
    -QUAD.NO,
    -QUAD.ID,
    -TEAM.NO,
    -TEAM.ID,
    -TEAM
  )

#We need to split our data for our analysis
set.seed(1)
idx <- sample(1:nrow(FDATA.df), 0.6 * nrow(FDATA.df))
train.df <- FDATA.df[idx, ]
test.df <- FDATA.df[-idx, ]

#This gives our linear regression model with all data points from train.df
reg_model <- lm(ROUND ~ ., data = train.df)
summary(reg_model)


#Gives a model summary
model_summary <- summary(reg_model)
coefs <- model_summary$coefficients

#Ths removes intercept
coefs <- coefs[-1, ]

#This sorts by t value and gives our top 5
top5 <- head(coefs[order(abs(coefs[, "t value"]), decreasing = TRUE), ], 5)
print(top5)

#_______________________________________________________________________________
#Creating A Tree Model

#This fits the classification tree with the top 5 predictors
tree_model <- rpart(ROUND ~ SEED + TALENT + OREB..RANK + EFG. + K.TEMPO, data = train.df, method = "class",
                    control = rpart.control(minbucket = 50, maxdepth = 7))

#Plots the classification tree
rpart.plot(tree_model, extra=1, fallen.leaves=FALSE)

#Pruning the tree:
#The following is taken from class notes

#Fitting the initial tree
cv.ct <- tree_model 

#Finds the row with the minimum cross-validation error
minErrorRow <- cv.ct$cptable[which.min(cv.ct$cptable[,"xerror"]), ]

# Calculates the cutoff as min error + standard deviation
cutoff <- minErrorRow["xerror"] + minErrorRow["xstd"]

#Selects the best cp based on cutoff
best.cp <- cv.ct$cptable[cv.ct$cptable[,"xerror"] < cutoff, , drop = FALSE][1, "CP"]

#Prunes the tree
best.ct <- prune(cv.ct, cp = best.cp)

#Calculates the number of leaf nodes
sum(best.ct$frame$var == "<leaf>")

#Plots our tree
rpart.plot(best.ct, extra = 4, fallen.leaves = FALSE) #This plots the new tree

#______________________________________________________________________________
#Predictions:
#Used chat GPT to help use a new data set with the current tree

#Here is the 2025 only data set
Data_2025 <- read.csv("C:/Users/quack/Downloads/2025_Data.csv", stringsAsFactors = FALSE)

#We want to make sure all of the columns are the right type
Data_2025$SEED <- as.numeric(Data_2025$SEED)
Data_2025$TALENT <- as.numeric(Data_2025$TALENT)
Data_2025$`OREB..RANK` <- as.numeric(Data_2025$`OREB..RANK`)
Data_2025$`EFG.` <- as.numeric(Data_2025$`EFG.`)
Data_2025$K.TEMPO <- as.numeric(Data_2025$K.TEMPO)

#Predicts using our most pruned tree
predicted_rounds_next_year <- predict(best.ct, newdata = Data_2025, type = "class")

#Adds predictions to the dataset
Data_2025$PredictedRound <- as.numeric(as.character(predicted_rounds_next_year))

#Gets the highest predicted round
min_predicted_round <- min(data_2025$PredictedRound, na.rm = TRUE)

# Filter to see which teams are predicted to go that far
predicted_winners <- Data_2025 %>%
  filter(PredictedRound == min_predicted_round)

# Show results
print(predicted_winners)
