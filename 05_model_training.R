train = read.csv2("../data/train.csv", header= TRUE , sep = ",",   stringsAsFactors = FALSE)
submission = read.csv('../data/sample_submission.csv', header=TRUE, sep = ",")
test = read.csv('../data/test.csv', header=TRUE, sep = ",")


"
Entraï¿½nement des modï¿½les
- Logistic Regression
- Decision Tree
- Random Forest
- XGBoost ou LightGBM"





"Prï¿½parer les donnï¿½es pour le Machine Learning
Avant d'entraï¿½ner ton modï¿½le, il faut sï¿½parer les variables explicatives de la variable cible.

Dans ton projet :
- satisfaction = variable cible (Y).
- Toutes les autres variables utiles = variables explicatives (X).
- id = identifiant, pas une variable explicative pertinente"

# Variable cible
y <- train$satisfaction
y

# Variables explicatives
X <- train[, !names(train) %in% c("id", "satisfaction")]
str(X)

#Pour une rï¿½gression logistique, R sait gï¿½rer les facteurs automatiquement.
#transformation des char en factor
X$Gender <- as.factor(X$Gender)
X$Customer.Type <- as.factor(X$Customer.Type)
X$Type.of.Travel <- as.factor(X$Type.of.Travel)
X$Class <- as.factor(X$Class)
train$Arrival.Delay.in.Minutes <- as.integer(train$Arrival.Delay.in.Minutes)
median(train$Age, na.rm = TRUE)

set.seed(123)
#Cela permet de reproduire exactement la mï¿½me sï¿½paration ï¿½ chaque exï¿½cution.

# Sï¿½parer les indices par catï¿½gorie de satisfaction
indices <- split(
  seq_len(nrow(train)),
  train$satisfaction
)

# Prendre 80 % de chaque catï¿½gorie
train_indices <- unlist(
  lapply(indices, function(x) {
    sample(x, size = floor(0.8 * length(x)))
  })
)

#Cela permet de conserver approximativement la mï¿½me proportion de passagers satisfaits et insatisfaits dans les deux jeux de donnï¿½es. On appelle cela une sï¿½paration stratifiï¿½e.

# Crï¿½er les deux jeux de donnï¿½es
train_model <- train[train_indices, ]
validation <- train[-train_indices, ]
table(train_model$satisfaction)
# Vï¿½rifier les dimensions
dim(train_model)
dim(validation)

######  Regression 
'train_model$satisfaction <- factor(
  train_model$satisfaction,
  levels = c("neutral or dissatisfied", "satisfied")
)'
train_model$satisfaction <- factor(
  train_model$satisfaction,
)
validation$satisfaction <- factor(
  train_model$satisfaction,
)
table(train_model$satisfaction)

'validation$satisfaction <- factor(
  validation$satisfaction,
  levels = c("neutral or dissatisfied", "satisfied")
)'
validation$satisfaction
##############################################################################################

#Customer.Type Class Type.of.Travel Gender
modele_logistique <- glm(
  satisfaction ~ .- id ,
  data = train_model,
  family = binomial
)



#enlever les var categorielle unique il faut min 2 sortes.
"glm() permet de créer un modèle linéaire généralisé.
satisfaction ~ . signifie que l'on utilise toutes les autres variables pour prédire la satisfaction.
- id exclut l'identifiant.
family = binomial indique qu'il s'agit d'une classification binaire."

summary(modele_logistique)

"Call:
glm(formula = satisfaction ~ . - id, family = binomial, data = train_model)

Deviance Residuals: 
    Min       1Q   Median       3Q      Max  
-2.9520  -0.4907  -0.1881   0.4443   4.3443  

Coefficients:
                                    Estimate Std. Error  z value Pr(>|z|)    
(Intercept)                       -7.543e+00  3.387e-02 -222.693  < 2e-16 ***
Age                               -8.632e-03  3.511e-04  -24.585  < 2e-16 ***
Flight.Distance                    3.228e-07  5.301e-06    0.061    0.951    
Inflight.wifi.service              3.225e-01  5.374e-03   59.999  < 2e-16 ***
Departure.Arrival.time.convenient -1.353e-01  4.215e-03  -32.099  < 2e-16 ***
Ease.of.Online.booking            -9.591e-02  5.928e-03  -16.180  < 2e-16 ***
Gate.location                      3.614e-02  4.464e-03    8.098 5.61e-16 ***
Food.and.drink                    -5.970e-02  4.764e-03  -12.531  < 2e-16 ***
Online.boarding                    6.390e-01  4.914e-03  130.025  < 2e-16 ***
Seat.comfort                       7.053e-02  6.029e-03   11.698  < 2e-16 ***
Inflight.entertainment             6.313e-02  6.754e-03    9.346  < 2e-16 ***
On.board.service                   3.015e-01  4.557e-03   66.156  < 2e-16 ***
Leg.room.service                   1.946e-01  3.808e-03   51.102  < 2e-16 ***
Baggage.handling                   1.921e-01  5.241e-03   36.652  < 2e-16 ***
Checkin.service                    2.996e-01  3.822e-03   78.398  < 2e-16 ***
Cleanliness                        1.949e-01  5.597e-03   34.823  < 2e-16 ***
Departure.Delay.in.Minutes         5.428e-03  1.315e-03    4.127 3.68e-05 ***
Arrival.Delay.in.Minutes          -2.478e-02  1.384e-03  -17.902  < 2e-16 ***
GenderMale                         9.493e-02  8.299e-03   11.439  < 2e-16 ***
Customer.TypeLoyal Customer        1.820e+00  1.350e-02  134.781  < 2e-16 ***
Type.of.TravelPersonal Travel     -2.317e+00  1.472e-02 -157.359  < 2e-16 ***
ClassEco                          -6.297e-01  1.199e-02  -52.503  < 2e-16 ***
ClassEco Plus                     -7.144e-01  2.188e-02  -32.656  < 2e-16 ***
---
Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

(Dispersion parameter for binomial family taken to be 1)

    Null deviance: 768468  on 559476  degrees of freedom
Residual deviance: 385816  on 559454  degrees of freedom
  (230 observations effacées parce que manquantes)
AIC: 385862

Number of Fisher Scoring iterations: 5
"


#pour obtenir les propabilite de satisfaction 
probabilites <- predict(
  modele_logistique,
  newdata = validation,
  type = "response"
)

head(probabilites)
"

         3         15         17         19         20         35 
0.14908151 0.06271365 0.41845841 0.96424756 0.91498288 0.70505767 
"

predictions <- ifelse(
  probabilites >= 0.5,
  "satisfied",
  "neutral or dissatisfied   "
)

predictions <- factor(
  predictions,
#  levels = levels(validation$satisfaction)
)

head(predictions)
"
3                      15                      17                      19                      20 
neutral or dissatisfied neutral or dissatisfied neutral or dissatisfied               satisfied               satisfied 
                     35 
              satisfied 
Levels: neutral or dissatisfied satisfied
"

###################################################


install.packages("rpart")
library("rpart")
modele_arbre <- rpart(
  satisfaction ~ . - id,
  data = train_model,
  method = "class"
)
install.packages("rpart.plot")
library("rpart.plot")

rpart.plot(modele_arbre)

predictions_arbre <- predict(
  modele_arbre,
  newdata = validation,
  type = "class"
)

head(predictions_arbre)
"
3    15    17    19    20    35 
False False  True  True  True False 
Levels: False True
"

#####################################################
install.packages("randomForest")
library(randomForest)

modele_rf <- randomForest(
  satisfaction ~ . - id,
  data = train_model,
  ntree = 300,
  importance = TRUE
)

predictions_rf <- predict(
  modele_rf,
  newdata = validation
)

head(predictions_rf)

importance(modele_rf)

varImpPlot(
  modele_rf,
  main = "Importance des variables"
)

