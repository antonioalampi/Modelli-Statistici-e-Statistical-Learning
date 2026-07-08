#Progetto finale, Gruppo "Log-Normali"

library(MASS)
library(car)
library(caret) 
library(ggplot2)
library(mlbench)
library(car)
library(caret) 
library(lmtest)
library(mlbench) # Importing the package.
library(dplyr) # For glimpse function.
library(ggplot2)
library(purrr)
library(tidyr)
library(e1071) # For skewness and kurtosis functions
library(knitr)  # For tables
library(kableExtra) # For tables
library(ggpubr)
library(corrplot)
library(RColorBrewer)

data(BostonHousing) # Calling the data from mlbench
attach(BostonHousing)

#controllo missing values
anyNA(BostonHousing)

#view data
glimpse(BostonHousing)
head(BostonHousing, 10)
str(BostonHousing)
summary(BostonHousing)

#statistiche descrittive
#summary completo
sumStats <- function(x){   # An alternative summary function,              
  sum <- sum(x)            # sum, mean, variance, skewness, kurtosis statistics.
  min <- min(x)           
  max <- max(x)
  mean <- mean(x)
  q1 <- quantile(x,0.25);median <- median(x);q3 <- quantile(x,0.75)
  var <- var(x)
  skew <- skewness(x)
  kurt <- kurtosis(x)
  df <- data.frame(Sum = sum, Min = min, Max = max, Mean=mean, Q1=q1, Median = median,
                   Q3=q3, Variance = var, Skewness = skew, Kurtosis = kurt)
  df <- round(df,4)
}

summaries <- sapply(BostonHousing %>% select(where(is.numeric)), sumStats) 
summaries <- as.data.frame(summaries)
summaries

#Histograms
BostonHousing %>%
  keep(is.numeric) %>% 
  gather() %>% 
  ggplot(aes(value)) +
  facet_wrap(~ key, scales = "free") +
  geom_histogram() +
  theme_minimal()

#boxpots
BostonHousing %>%
  keep(is.numeric) %>% 
  gather() %>% 
  ggplot(aes(y=value)) +
  facet_wrap(~ key,scales="free") +
  geom_boxplot() +
  theme_minimal()

#barplot chas
ggplot(data=BostonHousing, aes(x=chas)) + 
  geom_bar() +
  geom_text(aes(label = scales::percent(..prop..), group = 1),
            fontface = "bold",colour = "#CE2929", size = 5,stat= "count") +
  theme_minimal()

#correlations
M <-cor(BostonHousing %>% select(-chas))
plot(BostonHousing %>% select(-chas))
# this plot is not clear
corrplot(M, type="upper", order="hclust",
         col=brewer.pal(n=8, name="RdYlBu"))

#scatter plots
BostonHousing %>%
  select(-chas) %>%
  gather(key, val, -medv) %>%
  ggplot(aes(x = val, y = medv)) +
  geom_point(alpha=0.1) +
  stat_smooth(formula = y ~ x,method = "loess",size = 1, se = TRUE, col = "red") +
  stat_smooth(formula = y ~ x,method = "lm",size = 1, se = TRUE, col = "blue") +
  facet_wrap(~key, scales = "free") +
  theme_minimal() +
  ggtitle("Scatter Plots of Target(medv) ~ Features") +
  stat_cor(aes(label = ..rr.label..), color = "red",
           geom = "label",size=2,hjust =0.01, vjust = 0.6)
#Red lines shows non-linear smooth, blue lines shows linear smooth between features and target. 

#trasformazione logaritmica della variabile
medvLog<-log(medv)
medvLog

#istogrammi variabile dipendente medv e medvLog
par(mfrow = c(2, 1))
hist(medv, col="#4769CF", main="hist of medv")
hist(medvLog, col="purple", main="hist of medvLog")

#MODELLO LINEARE con variabile medv logaritmo
model1 <- lm(medvLog~zn+indus+chas+nox+rm+age+dis+rad+tax+ptratio+b+lstat+crim, data = BostonHousing)
summary(model1)

#multicollinearity
vif(model1)
tol<-1/vif(model1)
tol

#tax and rad features can cause multicollinearity problem.
plot(tax,rad)
#correlation matrix
cor(BostonHousing %>% select_if(is.numeric)) > 0.90  # if correlation between features greater than 0.9 it turns TRUE
cor(BostonHousing$rad,BostonHousing$tax)

#homoskedasticity
plot(model1$residuals)

#controllo eteroschedasticita'.
#Test BP
bptest(model1)

#Test di White
fitMod1<-fitted(model1)
resMod1<-resid(model1)
f2<-fitMod1^2
r2<-resMod1^2
twhite<-lm(r2~fitMod1+f2)
summary(twhite)

#residui e ordinate stimate
residui<-resid(model1)
stimate<-fitted(model1)
plot(stimate,residui)

# RMSE
predicted.val<-predict(mod4)
error <- val-predicted.val
rmse <- sqrt(mean(error)^2)
rmse

#BETA REGRESSION 
library(betareg)

#trasformazione variabile dipendente per effettuare betareg:

#variabile medv: valore medio case --> valore max: 50
#house --> valore medio/valore max:
house<-medv/max(medv)
house
sort(house)
#imputazione valori = 1 --> 0.99 (non possono raggiungere 1)
for (i in 1:length(house)) {
  ifelse(house[i]==1,house[i]<-0.9760,house[i])
}
house  #nuova variabile dipendente con supporto (0,1)
summary(house)

#unione della variabile trasformata al dataset
ds<-cbind(BostonHousing, house)
ds
attach(ds)

#confronto istogrammi distribuzione variabile medv e nuova variabile house
par(mfrow = c(2, 1))
hist(medv, col="#4769CF", main="variabile medv (originale)")
hist(house, col="orange", main="variabile house (trasformata)")

#MODELLO 1 REGRESSIONE BETA
mod1<-betareg(house~zn+indus+chas+nox+rm+age+dis+rad+tax+ptratio+b+lstat+crim, data = ds, hessian = TRUE)
s1<-summary(mod1)
s1

aic1=-2*s1$loglik+2*(length(coefficients(mod1)))
aic1

#GRAFICO DINAMICO predicted vs actual
library(plotly)
predicted.house <- predict(mod1,BostonHousing)
pl1 <-BostonHousing %>% 
  ggplot(aes(house,predicted.house)) +
  geom_point(alpha=0.5) + 
  stat_smooth(aes(colour='black')) +
  xlab('Actual value of house') +
  ylab('Predicted value of house')+
  theme_bw()

ggplotly(pl1)

#residui modello 1
res1 <- residuals(mod1)
# Convert residuals to a DataFrame 
res1 <- as.data.frame(res1)
#plot residui (per vedere che andamento hanno)
ggplot(res1,aes(res1)) +  geom_histogram(fill='#4769CF',alpha=0.5)

par(mfrow=c(2,2))
plot(mod1)

#RMSE
error <- house-predicted.house
rmse <- sqrt(mean(error)^2)
rmse  #molto basso, ottimo

#VIF
vif(mod1)

#tolerance
(toll<-1/vif(mod1)) 

#indici di determinazione
( (vif(mod1)-1)/vif(mod1) )


#MODELLO 2 (eliminare regressori non significativi)
mod2<-betareg(house~zn+chas+nox+rm+dis+rad+tax+ptratio+b+lstat+crim, data = ds, hessian = TRUE)
s2<-summary(mod2)
s2

aic2=-2*s2$loglik+2*(length(coefficients(mod2)))
aic2
# l'aic e' diminuito, il modello e' migliorato

# VIF
vif(mod2)
# i valori del vif sono tutti molto bassi e inferiori (di molto) a 10

# TOLERANCE
(toll<-1/vif(mod2)) 

# calcolo degli indici di determinazione
( (vif(mod2)-1)/vif(mod2) )
# gli indici di determinazione sono tutti molto piccoli

#residui modello 2
res2 <- residuals(mod2)
# Convert residuals to a DataFrame 
res2 <- as.data.frame(res2)
#plot residui (per vedere che andamento hanno)
ggplot(res2,aes(res2)) +  geom_histogram(fill='orange',alpha=0.5)

# RMSE
predicted.house2<-predict(mod2)
error <- house-predicted.house2
rmse <- sqrt(mean(error)^2)
rmse

#MODELLO 3 (con specificazione su phi) --> MODELLO FINALE SCELTO
mod3<-betareg(house~zn+chas+nox+rm+dis+rad+tax+ptratio+b+lstat+crim
              |zn+chas+nox+rm+dis+rad+tax+ptratio+b+lstat+crim, data = ds, hessian = TRUE)
s3<-summary(mod3)
s3
aic3=-2*s3$loglik+2*(length(coefficients(mod3)))
aic3
# l'aic e' diminuito, il modello nel complesso e' migliorato

#residui modello 3
res3 <- residuals(mod3)
res3 <- as.data.frame(res3)
ggplot(res3,aes(res3)) +  geom_histogram(fill='purple',alpha=0.5)

#residui e ordinate stimate
fit3<-fitted(mod3)
ress<-resid(mod3)
plot(fit3,ress)
#i residui non sembrano essere informativi e presentano qualche outlier

#RMSE
predicted.val<-predict(mod3)
error <- house-predicted.val
rmse <- sqrt(mean(error)^2)
rmse

# GRAFICO DINAMICO
predicted.house <- predict(mod3,BostonHousing)
pl3 <-BostonHousing %>% 
  ggplot(aes(house,predicted.house)) +
  geom_point(alpha=0.5) + 
  stat_smooth(aes(colour='black')) +
  xlab('Actual value of house') +
  ylab('Predicted value of house')+
  theme_bw()

ggplotly(pl3)

# Test Breusch-Pagan
res12<-ress^2
modres12<-lm(res12~dis+rad+b+lstat)
summary(modres12)
# accettiamo l'ipotesi di omoschedasticita'. (pvalue = 0.5158)
 
# Test White
fit12<-fit3^2
modresW<-lm(res12~fit3+fit12)
summary(modresW)
# accettiamo l'ipotesi di omoschedasticita'. (pvalue = 0.2416)


