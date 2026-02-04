
source_dir<-"C:/Users/athar/OneDrive/Desktop/Atharv/SYS 4021/Code"
data_dir<- "C:/Users/athar/OneDrive/Desktop/Atharv/SYS 4021/Data/traindata2024"

setwd(source_dir)
source("AccidentInput.R")

setwd(data_dir)
library(ggplot2)
library(psych)

accident_list<-file.inputl("C:/Users/athar/OneDrive/Desktop/Atharv/SYS 4021/Data/traindata2024")

all_vars<-colnames(accident_list[[1]])
accident_data<-combine.data(accident_list,all_vars)

### ran ^ this already 

summary(accident_data$HIGHSPD)
summary(accident_data$EQPDMG)

ggplot(accident_data,
       aes(factor(YEAR), EQPDMG)) +
  geom_boxplot() +
  scale_y_log10()

ggplot(accident_data,
       aes(factor(YEAR), TOTKLD)) +
  geom_boxplot() +
  scale_y_log10()

ggplot(accident_data,
       aes(factor(YEAR), TRKDMG)) +
  geom_boxplot() +
  scale_y_log10()

ggplot(accident_data,
       aes(factor(YEAR), TOTINJ)) +
  geom_boxplot() +
  scale_y_log10()

ggplot(accident_data,
       aes(factor(YEAR), CARSDMG)) +
  geom_boxplot() +
  scale_y_log10()

hist(accident_data$TRNSPD,
     main = "Histogram of TRNSPD",
     xlab = "Train Speed",
     col = "lightblue", breaks = 30)


print(cor(accident_data$TRKDMG,accident_data$ACCDMG))


sum(accident_data$ACCDMG > 1500000, na.rm = TRUE)

sum(accident_data$TOTKLD > 0, na.rm = TRUE)

ggplot(accident_data, aes(x = TYPE)) +
  geom_bar(fill = "steelblue") +
  labs(title = "Frequency of Accident Types",
       x = "Accident Type", y = "Count") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
library(dplyr)

top5 <- accident_data %>% count(CAUSE, sort = TRUE) %>% slice(1:5)

ggplot(top5, aes(x = reorder(CAUSE, -n), y = n)) +
  geom_bar(stat = "identity", fill = "darkgreen")