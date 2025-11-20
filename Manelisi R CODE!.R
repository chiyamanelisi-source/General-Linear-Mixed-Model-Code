#Manelisi Statistical Analysis -  02/10/2025

options(scipen = 999)
library(readxl)
library(ggplot2)
library(glmmTMB)
library(DHARMa)
library(emmeans)
library(car)


Data <- read_excel("ManelisiAveragedData.xlsx")
Data$Fish_ID <- as.factor(Data$Fish_ID)
Data$Anaesthetic <- as.factor(Data$Anesthetic)
Data$Stage <- as.factor(Data$Stage)
Data$Response <- as.numeric(Data$Response)


str(Data)

ggplot(Data, aes(x = Stage, y = Response, fill = Anesthetic)) +
  geom_boxplot(position = position_dodge(width = 0.8), outlier.shape = NA) +
  labs(
    title = "Anesthetic induction stages",
    x = "Anesthesia induction stage",
    y = "Time (s)"
  ) +
  theme_classic() + 
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.line = element_line(colour = "black", linewidth = 0.6),
    panel.border = element_blank(),
    legend.position = "right",
    plot.title = element_text(hjust = 0.5)
  )

print(plot)

#General Linear Mixed Model

model_glmm <- glmmTMB(Response ~ Anesthetic * Stage + (1|Fish_ID),
                      family = Gamma(link = "log"),
                      data = Data)

summary(model_glmm)

res <- simulateResiduals(model_glmm, n = 1000)
plot(res)                
testDispersion(res)      
testZeroInflation(res)   

# Residual vs fitted

plotResiduals(res, form = Data$Stage)
plotResiduals(res, form = Data$Anaesthetic)

resid_glmm <- residuals(model_glmm, type = "deviance")

# Shapiro-Wilk test (normality of residuals, not crucial for GLM)
shapiro.test(resid_glmm)

# Levene's test for homogeneity of variance
leveneTest(Response ~ Anaesthetic, data = Data)

# Estimated marginal means (on response scale)
emm <- emmeans(model_glmm, ~ Anesthetic * Stage, type = "response")
emm

# Pairwise comparisons
pairs(emm, by = "Stage", type = "response")
pairs(emm, by = "Anesthetic", type = "response")

plot(emm, comparisons = TRUE) +       #visualizing predicted means
  theme_classic()



#References

citation("glmmTMB")
citation("DHARMa")
citation("car")
citation("emmeans")

