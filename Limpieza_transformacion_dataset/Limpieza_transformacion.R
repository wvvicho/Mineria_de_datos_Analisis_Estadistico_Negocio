install.packages("readxl")
library(readxl)

dataset <- read_excel("./dataset_sucio.xlsx")

summary(dataset)