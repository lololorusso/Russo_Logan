#Load the data
data <- read.table("fat.dat.txt")
View(data)
str(data)
summary(data)
names(data)

#naming columns
names(data)<- c("case_number",
                "bodyfat_brozek",
                "bodyfat_siri",
                "density",
                "age",
                "weight",
                "height",
                "adiposity_index",
                "fat_free_weight",
                "neck_cm",
                "chest_cm",
                "abdomen_cm",
                "hip_cm",
                "thigh_cm",
                "knee_cm",
                "ankle_cm",
                "biceps_cm",
                "forearm_cm",
                "wrist_cm")

#Cleaning data
data$height[42] <- 69.5
data$density[48] <- 457 / (data$bodyfat_brozek[48] + 414.2)
data$density[76] <- 457 / (data$bodyfat_brozek[76] + 414.2)
data$density[96] <- 457 / (data$bodyfat_brozek[96] + 414.2)
#Remove row 182
data <- data[data$bodyfat_brozek !=0,]

#Correlation test
cor(data$bodyfat_brozek, data$abdomen_cm)
cor(data$bodyfat_brozek, data$weight)
cor(data$bodyfat_brozek, data$neck_cm)
cor(data$bodyfat_brozek, data$height)

#scatterplots
install.packages("ggplot2")
library(ggplot2)
ggplot(data, aes(x = abdomen_cm, y = bodyfat_brozek)) +
  geom_point() +
  geom_smooth(method="lm") +
  labs(title="Abdomen vs Body Fat")
ggplot(data, aes(x = weight, y = bodyfat_brozek)) +
  geom_point() +
  geom_smooth(method="lm") +
  labs(title="Weight vs Body Fat")
ggplot(data, aes(x = neck_cm, y = bodyfat_brozek)) +
  geom_point() +
  geom_smooth(method="lm") +
  labs(title="Neck Circumference vs Body Fat")
ggplot(data, aes(x = height, y = bodyfat_brozek)) +
  geom_point() +
  geom_smooth(method="lm") +
  labs(title="Height vs Body Fat")

#simple linear regression
simpmodel <- lm(bodyfat_brozek ~ abdomen_cm, data=data)
summary(simpmodel)

#multiple regression
multmodel <- lm(bodyfat_brozek ~ age + weight + height + abdomen_cm + chest_cm + hip_cm, data=data)
summary(multmodel)
