train = read.csv2("../data/train.csv", header= TRUE , sep = ",")
submission = read.csv('../data/sample_submission.csv', header=TRUE, sep = ",")
test = read.csv('../data/test.csv', header=TRUE, sep = ",")



"Feature Engineering
- Cr�er de nouvelles variables
- Transformer les variables cat�gorielles
- Standardiser certaines variables num�riques si n�cessaire
"


"Transformer les variables cat�gorielles"
train$Gender <- as.factor(train$Gender)
train$Customer.Type <- as.factor(train$Customer.Type)
train$Type.of.Travel <- as.factor(train$Type.of.Travel)
train$Class <- as.factor(train$Class)
train$satisfaction <- as.factor(train$satisfaction)

#Creation d une variable de retard total 
train$Total.Delay <- train$Departure.Delay.in.Minutes +
  train$Arrival.Delay.in.Minutes

#creation de categorie de distance 
train$Flight.Distance.Category <- cut(
  train$Flight.Distance,
  breaks = c(0, 1000, 3000, Inf),
  labels = c("Court", "Moyen", "Long")
)

table(train$Flight.Distance.Category)
#Tu obtiens trois cat�gories : - Court : jusqu'� 1 000 km. - Moyen : de 1 000 � 3 000 km. - Long : plus de 3 000 km.

prop.table(
  table(train$Flight.Distance.Category, train$satisfaction),
  margin = 1
) * 100



