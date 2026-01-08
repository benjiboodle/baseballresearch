#bring in los datas
library(readr)
library(dplyr)
library(MASS)
library(car)
library(ggplot2)
library(stringr)
velobiomechs <- read.csv("C:/Users/benta/Documents/Data For Extra Projects/starting data.csv")
df <- subset(velobiomechs, select = -c(session, pitch_type))
#recoding
df$p_throws = str_replace(df$p_throws, "R", "0")
df$p_throws = str_replace(df$p_throws, "L", "1")
df <- data.frame(df, row.names = 1)
str(df)
colSums(is.na(df))
df$p_throws = as.integer(df$p_throws)
str(df)
#data imputation
library(mice)
md.pattern(df)
imp_df <- complete(mice(df, method = "pmm"))
colSums(is.na(imp_df))
finaldf <- imp_df
#okay so now we do some regression type stuff
lm <- lm(data = finaldf, pitch_speed_mph~.)
smy<- summary(lm)
t_values <- smy$coefficients[, "t value"]
t_values <- abs(t_values)
tvals <- as.data.frame(t_values)
tvals <- data.frame(
  variable = rownames(tvals),
  t_value = tvals$t_value
)
tvals <- tvals[order(tvals$t_value, decreasing = TRUE), ]
vars <- (tvals$variable[1:15])
#too much multicollinearity; we will try regular regression
reg_formula <- as.formula(
  paste("pitch_speed_mph ~", paste(vars, collapse = " + "))
)

newlm <- lm(data = finaldf, reg_formula)
summary(newlm)
vif(lm)

emptylm = lm(pitch_speed_mph~1, data = finaldf)
step(emptylm, direction = "forward", scope=formula(lm), trace=T, k = log(length(finaldf$pitch_speed_mph)))
summary((step(emptylm, direction = "forward", scope=formula(lm),k = log(length(finaldf$pitch_speed_mph)), trace=F)))
tail((step(emptylm, direction = "forward", scope=formula(lm), k = log(length(finaldf$pitch_speed_mph)), trace=F))$anova$AIC, n=1)
summary((step(emptylm, direction = "both", scope=formula(lm), k = log(length(finaldf$pitch_speed_mph)), trace=F)))
tail((step(emptylm, direction = "both", scope=formula(lm), k = log(length(finaldf$pitch_speed_mph)), trace=F))$anova$AIC, n=1)

#try increasing the penalty to simplify the model
summary((step(emptylm, direction = "both", scope=formula(lm), k = 12, trace=F)))
finallm <- lm(data = finaldf, pitch_speed_mph~elbow_transfer_fp_br+max_shoulder_internal_rotational_velo+
                max_torso_rotational_velo+shoulder_horizontal_abduction_fp+torso_rotation_mer+pelvis_rotation_fp)
vif(finallm)
summary(finallm)

#okay i guess we'll check for outliers?
#Cook's D
sort(cooks.distance(finallm))
barplot(cooks.distance(finallm), ylim = (0:1.1))
abline(1,0)

#hatvalues for high
k = 6
n = 411
sort(hatvalues(finallm))
barplot(hatvalues(finallm))
abline((2*((k+1)/n)),0)

2*(k+1)/n
sort(hatvalues((finallm)), decreasing = TRUE)
#22 outliers
22/411
#DF FITS
sort(abs(dffits(finallm)))
2*(sqrt(k+1)/n)
barplot(dffits(finallm))
abline(2*sqrt((k+1)/n),0)
abline(-2*sqrt((k+1)/n),0)

#check normality
#qqnorm and line low
qqnorm(rstudent(finallm))
qqline(rstudent(finallm))

#AIC model
#plot fitted
plot(finallm$fitted.values)
#run order
plot(rstudent(finallm))
#partials for each regressor with rstudent
plot(finaldf$elbow_transfer_fp_br, rstudent(finallm))
#2700 but the pitch was 88.6 mph...
plot(finaldf$max_shoulder_internal_rotational_velo, rstudent(finallm))
plot(finaldf$max_torso_rotational_velo, rstudent(finallm))
plot(finaldf$shoulder_horizontal_abduction_fp, rstudent(finallm))
plot(finaldf$torso_rotation_mer, rstudent(finallm))
plot(finaldf$pelvis_rotation_fp, rstudent(finallm))


#no and on each regressor
#elbow energy transfer
noELBlm = lm(data = finaldf, pitch_speed_mph~max_shoulder_internal_rotational_velo+
                max_torso_rotational_velo+shoulder_horizontal_abduction_fp+torso_rotation_mer+pelvis_rotation_fp)
uponELBlm = lm(data = finaldf, elbow_transfer_fp_br~max_shoulder_internal_rotational_velo+
                 max_torso_rotational_velo+shoulder_horizontal_abduction_fp+torso_rotation_mer+pelvis_rotation_fp)
plot(resid(uponELBlm), resid(noELBlm))
#shoulder ro int velo
noSRIVlm = lm(data = finaldf, pitch_speed_mph~elbow_transfer_fp_br+max_torso_rotational_velo+
                shoulder_horizontal_abduction_fp+torso_rotation_mer+pelvis_rotation_fp)
uponSRIVlm = lm(data = finaldf, max_shoulder_internal_rotational_velo~elbow_transfer_fp_br+max_torso_rotational_velo+
                  shoulder_horizontal_abduction_fp+torso_rotation_mer+pelvis_rotation_fp)
plot(resid(uponSRIVlm), resid(noSRIVlm))
#torso ro velo
noTRVlm = lm(data = finaldf, pitch_speed_mph~elbow_transfer_fp_br+max_shoulder_internal_rotational_velo+
               shoulder_horizontal_abduction_fp+torso_rotation_mer+pelvis_rotation_fp)
uponTRVlm = lm(data = finaldf, max_torso_rotational_velo~elbow_transfer_fp_br+max_shoulder_internal_rotational_velo+
                 shoulder_horizontal_abduction_fp+torso_rotation_mer+pelvis_rotation_fp)
plot(resid(uponTRVlm), resid(noTRVlm))

#ho abduct shoulder fp
noHASlm = lm(data = finaldf, pitch_speed_mph~elbow_transfer_fp_br+max_shoulder_internal_rotational_velo+
               max_torso_rotational_velo+torso_rotation_mer+pelvis_rotation_fp)
uponHASlm = lm(data = finaldf, shoulder_horizontal_abduction_fp~elbow_transfer_fp_br+max_shoulder_internal_rotational_velo+
                 max_torso_rotational_velo+torso_rotation_mer+pelvis_rotation_fp)
plot(resid(uponHASlm), resid(noHASlm))
#torso ro mer
noTRMlm = lm(data = finaldf, pitch_speed_mph~elbow_transfer_fp_br+max_shoulder_internal_rotational_velo+
               max_torso_rotational_velo+shoulder_horizontal_abduction_fp+pelvis_rotation_fp)
uponTRMlm = lm(data = finaldf, torso_rotation_mer~elbow_transfer_fp_br+max_shoulder_internal_rotational_velo+
                 max_torso_rotational_velo+shoulder_horizontal_abduction_fp+pelvis_rotation_fp)
plot(resid(uponTRMlm), resid(noTRMlm))
#pelvis ro fp
noPRFlm = lm(data = finaldf, pitch_speed_mph~elbow_transfer_fp_br+max_shoulder_internal_rotational_velo+
               max_torso_rotational_velo+shoulder_horizontal_abduction_fp+torso_rotation_mer)
uponPRFlm = lm(data = finaldf, pelvis_rotation_fp~elbow_transfer_fp_br+max_shoulder_internal_rotational_velo+
                 max_torso_rotational_velo+shoulder_horizontal_abduction_fp+torso_rotation_mer)
plot(resid(uponPRFlm), resid(noPRFlm))

library(ggplot2)
#velo vs elbow energy transfer
ggplot(data = finaldf, aes(pitch_speed_mph, elbow_transfer_fp_br))+
  geom_point(color = "darkred")+
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, color = "skyblue2")+
  geom_text(
    x = 70,
    y = 400,
    label = paste0("R² = ", round((cor(finaldf$pitch_speed_mph, finaldf$elbow_transfer_fp_br)^2), 2)))
#energy transfer across throwing elbow between foot plant and ball release

#velo vs internal shoulder ro velo
ggplot(data = finaldf, aes(pitch_speed_mph, max_shoulder_internal_rotational_velo))+
  geom_point(color = "darkred")+
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, color = "skyblue2")+
  geom_text(
    x = 70,
    y = 4000,
    label = paste0("R² = ", round((cor(finaldf$pitch_speed_mph, finaldf$max_shoulder_internal_rotational_velo)^2), 2)))


#velo vs torso rotational velo
ggplot(data = finaldf, aes(pitch_speed_mph, max_torso_rotational_velo))+
  geom_point(color = "darkred")+
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, color = "skyblue2")+
  geom_text(
    x = 70,
    y = 1300,
    label = paste0("R² = ", round((cor(finaldf$pitch_speed_mph, finaldf$max_torso_rotational_velo)^2), 2)))


#velo vs shoulder ho abduction fp
ggplot(data = finaldf, aes(pitch_speed_mph, shoulder_horizontal_abduction_fp))+
  geom_point(color = "darkred")+
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, color = "skyblue2")+
  geom_text(
    x = 70,
    y = 60,
    label = paste0("R² = ", round((cor(finaldf$pitch_speed_mph, finaldf$shoulder_horizontal_abduction_fp)^2), 2)))


#velo vs torso rotation mer
ggplot(data = finaldf, aes(pitch_speed_mph, torso_rotation_mer))+
  geom_point(color = "darkred")+
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, color = "skyblue2")+
  geom_text(
    x = 70,
    y = 130,
    label = paste0("R² = ", round((cor(finaldf$pitch_speed_mph, finaldf$torso_rotation_mer)^2), 2)))


#velo vs pelvis rotation fp
ggplot(data = finaldf, aes(pitch_speed_mph, pelvis_rotation_fp))+
  geom_point(color = "darkred")+
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, color = "skyblue2")+
  geom_text(
    x = 70,
    y = 70,
    label = paste0("R² = ", round((cor(finaldf$pitch_speed_mph, finaldf$pelvis_rotation_fp)^2), 2)))


#try to find correlation coef for every column and mph
r2_values <- sapply(finaldf, function(x) {
  cor(finaldf$pitch_speed_mph, x, use = "complete.obs")^2
})

# Remove the pitch_speed_mph vs itself (optional)
r2_values <- r2_values[names(r2_values) != "pitch_speed_mph"]

# Sort descending if you want
r2_values <- sort(r2_values, decreasing = TRUE)

r2_values <- as.data.frame(r2_values)


#try to find correlation coef for every column and elbow energy transfer
r2_values <- sapply(finaldf, function(x) {
  cor(finaldf$elbow_transfer_fp_br, x, use = "complete.obs")^2
})

# Remove the pitch_speed_mph vs itself (optional)
r2_values <- r2_values[names(r2_values) != "elbow_transfer_fp_br"]

# Sort descending if you want
r2_values <- sort(r2_values, decreasing = TRUE)

r2_values <- as.data.frame(r2_values)

#try to find correlation coef for every column and elbow energy transfer
r2_values <- sapply(finaldf, function(x) {
  cor(finaldf$shoulder_transfer_fp_br, x, use = "complete.obs")^2
})

# Remove the pitch_speed_mph vs itself (optional)
r2_values <- r2_values[names(r2_values) != "shoulder_transfer_fp_br"]

# Sort descending if you want
r2_values <- sort(r2_values, decreasing = TRUE)

r2_values <- as.data.frame(r2_values)


#try to find correlation coef for every column and thorax distal energy transfer
r2_values <- sapply(finaldf, function(x) {
  cor(finaldf$thorax_distal_transfer_fp_br, x, use = "complete.obs")^2
})

# Remove the pitch_speed_mph vs itself (optional)
r2_values <- r2_values[names(r2_values) != "thorax_distal_transfer_fp_br"]

# Sort descending if you want
r2_values <- sort(r2_values, decreasing = TRUE)

r2_values <- as.data.frame(r2_values)

#train/test split and see if we can get some good predictions
set.seed(42)
ttdf <- finaldf[sample(nrow(finaldf)),]
y <- ttdf$pitch_speed_mph
ttdf <- subset(ttdf, select = -c(pitch_speed_mph))
#y splits
y_train <- y[1:329]
y_test <- y[330:411]

#x splits
columns = c("elbow_transfer_fp_br", "max_shoulder_internal_rotational_velo",
            "max_torso_rotational_velo","shoulder_horizontal_abduction_fp",
            "torso_rotation_mer","pelvis_rotation_fp")
x_train <- ttdf[1:329, columns]
x_test <- ttdf[330:411, columns]

x_train$y <- y_train

lm_fit <- lm(data = x_train, y~.)

y_pred <- predict(lm_fit, x_test)

rmse <- sqrt(mean((y_test - y_pred)^2))
r2   <- cor(y_test, y_pred)^2


plot_df <- data.frame(
  index = rownames(x_test),
  actual = y_test,
  predicted = y_pred
)

ggplot(plot_df, aes(x = index)) +
  geom_point(aes(y = actual, color = "Actual"), linewidth = 1, group = 1) +
  geom_point(aes(y = predicted, color = "Predicted"), linewidth = 1, group = 1) +
  geom_line(aes(y = actual, color = "Actual"), linewidth = 1, group = 1) +
  geom_line(aes(y = predicted, color = "Predicted"), linewidth = 1, group = 1) +
  labs(
    x = "Observation Index",
    y = "Pitch Speed (mph)",
    color = "",
    title = "Actual vs Predicted Pitch Speed"
  ) +
  theme_minimal()

pldf <- plot_df[order(plot_df$actual, decreasing = F), ]
pldf$index <- seq_len(nrow(pldf))
ggplot(pldf, aes(x = index)) +
  geom_point(aes(y = actual, color = "Actual"), linewidth = 1, group = 1) +
  geom_point(aes(y = predicted, color = "Predicted"), linewidth = 1, group = 1) +
  geom_line(aes(y = actual, color = "Actual"), linewidth = 1, group = 1) +
  geom_line(aes(y = predicted, color = "Predicted"), linewidth = 1, group = 1) +
  labs(
    x = "Observation Index",
    y = "Pitch Speed (mph)",
    color = "",
    title = "Actual vs Predicted Pitch Speed"
  ) +
  theme_minimal()
#velo is very based on energy transferring across the upper body, the rotation of the arm
#across the body, and the force on the pushoff vertically and horizontal of the back leg