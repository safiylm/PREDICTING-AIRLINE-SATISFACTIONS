train = read.csv2("../data/train.csv", header= TRUE , sep = ",")
submission = read.csv('../data/sample_submission.csv', header=TRUE, sep = ",")
test = read.csv('../data/test.csv', header=TRUE, sep = ",")


"###1. Decouverte des donn�es (EDA)###"

summary(train)
head(train)
dim(train)
names(train)
is.na(train)
is.null(train)
#duplicated(train)


summary(submission)
head(submission)
dim(submission)
names(submission)
is.na(submission)
is.null(submission)
#duplicated(submission)


summary(test)
head(test)
dim(test)
names(test)
is.na(test)
is.null(test)
#duplicated(test)


#if duplicated(test)==true unique(train) distinct(train)

#renvoie une erreur si x contient au moins un NA
na.fail(train)

"# teste si x contientau moins un �l�m�nt N"
anyNA(train)
anyNA(submission)
anyNA(test)#contient un NA 

na.omit(test) #supprime les observations manquantes (not�es NA)

