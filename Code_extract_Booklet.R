install.packages("kstMatrix")
# Extract Booklet 1 - pre from Data
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
data = readxl::read_xlsx("mathe_lin.xlsx")

library(tidyverse)
data_b1_pre <- data %>% filter(BookletT1 == 1) %>% select(-c(BookletT1, BookletT2))

# show witch values are in the data
unique(unlist(data_b1_pre))

# dichotomise
data_b1_pre[data_b1_pre == 9999] <- NA
data_b1_pre[data_b1_pre == 666] <- NA

# test
unique(unlist(data_b1_pre))

# get insight into NA distribution
summary(colSums(is.na(data_b1_pre)))

data_b1_pre <- data_b1_pre[,colSums(is.na(data_b1_pre))<3]

rowSums(is.na(data_b1_pre))
data_b1_pre <- data_b1_pre[rowSums(is.na(data_b1_pre))<5,]

sum(is.na(data_b1_pre))

data_b1_pre[is.na(data_b1_pre)] <- 0


# Chose the same items from the second measure point

# get pure item codes
items = substring(colnames(data_b1_pre), 3)
items = colnames(data_b1_pre)
# extract the second measure point from the data
data_post = data %>% select(starts_with("s2"))

# extract only the chosen items from the first measure point
keep_cols = substring(colnames(data_post), 3) %in% items
data_b1_post = data_post[,keep_cols]

# dichotomise
unique(unlist(data_b1_post))
rowSums(data_b1_post == 777)
data_b1_post[data_b1_post == 9999] <- NA
data_b1_post[data_b1_post == 666] <- NA
data_b1_post[data_b1_post == 777] <- 0


data_b1_post = data_b1_post[rowSums(is.na(data_b1_post)) < 2, ]
colSums(is.na(data_b1_post))
# item s2m31b481 is problematic

data_b1_pre = data_b1_pre %>% select(-m31b481)
data_b1_post = data_b1_post %>% select(-s2m31b481)


#test colnames
identical(colnames(data_b1_pre), substring(colnames(data_b1_post), 3))
colnames(data_b1_pre) = substring(colnames(data_b1_pre), 3)
colnames(data_b1_post) = colnames(data_b1_pre)
# combine the datasets
data_b1_long = bind_rows(data_b1_pre, data_b1_post)

# resulting datasets
data_b1_pre
data_b1_post
data_b1_long

saveRDS(data_b1_pre, file = file.path("Results_Str", "dat_b1_pre.rds"))
saveRDS(data_b1_post, file = file.path("Results_Str", "dat_b1_post.rds"))
saveRDS(data_b1_long, file = file.path("Results_Str", "dat_b1_long.rds"))

data_b1_pre = readRDS("Results_Str/dat_b1_pre.rds")
data_b1_post = readRDS("Results_Str/dat_b1_post.rds")
data_b1_long = readRDS("Results_Str/dat_b1_long.rds")

# get IITA results
library(DAKS)
sr_b1_pre = iita(data_b1_pre, v=1)
sr_b1_post = iita(data_b1_post, v=1)
sr_b1_long = iita(data_b1_long, v=1)

#save the objects
saveRDS(sr_b1_pre, file = file.path("Results_Str", "sr_b1_pre.rds"))
saveRDS(sr_b1_post, file = file.path("Results_Str", "sr_b1_post.rds"))
saveRDS(sr_b1_long, file = file.path("Results_Str", "sr_b1_long.rds"))
#load the objects
sr_b1_pre = readRDS("Results_Str/sr_b1_pre.rds")
sr_b1_post = readRDS("Results_Str/sr_b1_post.rds")
sr_b1_long = readRDS("Results_Str/sr_b1_long.rds")


imp_pre = sr_b1_pre$implications
imp_post = sr_b1_post$implications
imp_long = sr_b1_long$implications

common_pre_post = intersect(imp_pre, imp_post)
common_all = intersect(common_pre_post, imp_long)

only_long = setdiff(imp_long, union(imp_pre, imp_post))
only_pre = setdiff(imp_pre, union(imp_long, imp_post))
only_post = setdiff(imp_post, union(imp_long, imp_pre))

# proceed with one of the surmise relations identified
library(kstMatrix)
sr_b1_long = kmiita2SR(sr_b1_long)
sr_b1_long_with_names = sr_b1_long
rownames(sr_b1_long_with_names) = colnames(data_b1_long)
colnames(sr_b1_long_with_names) = colnames(data_b1_long)

b_long = kmbasis(sr_b1_long)
plot(sr_b1_long, vertexshape = NULL, colors = "white")
plot(sr_b1_long_with_names, vertexshape = NULL, colors = "white")
plot(b_long, vertexshape = NULL, colors = "white")

# identified c as a total outlier, b and g as well
# test without them 
outliers = which(rowSums(sr_b1_long_with_names) < 4)
sr_b1_long_with_names_s = sr_b1_long_with_names[-outliers, -outliers]
class(sr_b1_long_with_names_s) <- class(sr_b1_long_with_names)
plot(sr_b1_long_with_names_s, vertexshape = NULL, colors = "white")


#better sr achieved
sr = sr_b1_long_with_names_s
colnames(sr) <- paste0("I", seq_len(ncol(sr)))
rownames(sr) <- paste0("I", seq_len(ncol(sr)))
b = kmbasis(sr)
plot(b, vertexshape = NULL, colors = "white")
sp = kmunionclosure(b)
plot(sp, vertexshape = NULL, colors = "white")

saveRDS(sp, file = file.path("Results_Str", "sp.rds"))
sp = readRDS("Results_Str/sp.rds")

#passe daten an
d_long = data_b1_long[,-outliers]
d_long = as.matrix(d_long)
d_pre = as.matrix(data_b1_pre[,-outliers])
d_post = as.matrix(data_b1_post[,-outliers])
colnames(d_long) = paste0("I", seq_len(ncol(sr)))
colnames(d_pre) = paste0("I", seq_len(ncol(sr)))
colnames(d_post) = paste0("I", seq_len(ncol(sr)))

#save the objects
saveRDS(d_pre, file = file.path("Results_Str", "d_pre.rds"))
saveRDS(d_post, file = file.path("Results_Str", "d_post.rds"))
saveRDS(d_long, file = file.path("Results_Str", "d_long.rds"))
#load the objects
d_pre = readRDS("Results_Str/d_pre.rds")
d_post = readRDS("Results_Str/d_post.rds")
d_long = readRDS("Results_Str/d_long.rds")

##################################
#calc fit indizes - they are all good - may be compared to the full data and to the pre and post data

# validate the knowledge space
val = kmvalidate(d_long, sp)
val$dist
val$DI
val$DA

val_pre = kmvalidate(d_pre, sp)
val_pre$dist
val_pre$DI
val_pre$DA

val_pre = kmvalidate(d_post, sp)
val_pre$dist
val_pre$DI
val_pre$DA

#validate the sr
valSR = kmSRvalidate(d_long, sr)
valSR$gamma
valSR$vc

##################################
#studnet assessment

result <- kmassessmentsimulation(d_pre, sp, "halfsplit", "Bayesian", 0.1, 0.1, NULL, NULL, 0.51)
colnames(result)
r = result %>% select(Pattern, State, `Assessment error`, Distance, `Net assessm. error`)
r
saveRDS(result, file = file.path("Results_Str", "r.rds"))
