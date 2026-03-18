library(readr)
Nihai_Veri_Seti <- read.csv("Stat_Proje_Nihai_Veri_Seti.csv")
View(Nihai_Veri_Seti)

library(ggplot2)
library(dplyr)


#DATA DESCRIPTION 


#4.1/4.2 -> Measures of central tendency & variation 


quality_data <- function(df = NULL) {
  if(is.null(df)) print("please pass a non-empty data frame")
  
  get_mode <- function(x) {
    x <- x[!is.na(x)]
    if (length(x) == 0) return(NA)
    ux <- unique(x)
    ux[which.max(tabulate(match(x, ux)))]
  }
  
  summary_table <- do.call(data.frame, 
                           list(
                             Min = sapply(df, function(x) min(x, na.rm = TRUE)),
                             Max = sapply(df, function(x) max(x, na.rm = TRUE)),
                             Mean = sapply(df, function(x) mean(x, na.rm = TRUE)),
                             Median = sapply(df, function(x) median(x, na.rm = TRUE)),
                             Mode = sapply(df, get_mode),
                             Range = sapply(df, function(x) if(is.numeric(x)) max(x, na.rm = TRUE) - min(x, na.rm = TRUE) else NA), 
                             IQR = sapply(df, function(x) IQR(x, na.rm = TRUE)),
                             Variance = sapply(df, function(x) var(x, na.rm = TRUE)),
                             SD = sapply(df, function(x) sd(x, na.rm = TRUE)),
                             Total = apply(df, 2, length),
                             NULL = sapply(df, function(x) sum(is.na(x))),
                             Unique = sapply(df, function(x) length(unique(x))),
                             DataType = sapply(df,class)
                             
                             
                           ))
  
  nums <- vapply(summary_table, is.numeric, FUN.VALUE = logical(1))
  summary_table[,nums] <- round(summary_table[,nums], digits = 2)
  return(summary_table)
}

df_quality <- quality_data(Nihai_Veri_Seti)
df_quality <- cbind(Columns = rownames(df_quality),
                    data.frame(df_quality, row.names = NULL))

write.csv(df_quality, "Data Quality Report.csv", row.names = FALSE)



#4.3 -> Measures of position (z-scores, percentiles, quartiles, outliers, boxplot)

Nihai_Veri_Seti$z_scores <- scale(Nihai_Veri_Seti$popularity)
print(Nihai_Veri_Seti$z_scores)

percentiles <- quantile(Nihai_Veri_Seti$popularity, probs = c(0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9), na.rm = TRUE)
print(percentiles)

Q1 <- quantile(Nihai_Veri_Seti$popularity, 0.25, na.rm = TRUE)
Q2 <- quantile(Nihai_Veri_Seti$popularity, 0.50, na.rm = TRUE)
Q3 <- quantile(Nihai_Veri_Seti$popularity, 0.75, na.rm = TRUE)
IQR <- Q3 - Q1 



lower_bound <- Q1 - 1.5 * IQR
upper_bound <- Q3 + 1.5 * IQR

Nihai_Veri_Seti$outlier <- Nihai_Veri_Seti$popularity < lower_bound | Nihai_Veri_Seti$popularity > upper_bound 

boxplot(Nihai_Veri_Seti$popularity, 
        main = "Boxplot of popularity", 
        ylab = "Values",
        outcol = "red")



#normal distribution, pearson correlation, histogram, CLT 

# Danceability has " W = 0.9467 " and " p value = 0.00000000000000022 ". So even " W " support for normality, " p-value " is so small that we reject the normality.
shapiro_danceability <- shapiro.test(Nihai_Veri_Seti$danceability)
shapiro_danceability

# Energy has " W = 0.9467 " and " p value = 0.00000000000000022 ". So even " W " support for normality, " p-value " is so small that we reject the normality.
shapiro_energy <- shapiro.test(Nihai_Veri_Seti$energy)
shapiro_energy

# Energy has " W = 0.9714 " and " p value = 0.00000000000000022 ". So even " W " support for normality, " p-value " is so small that we reject the normality.
shapiro_valence <- shapiro.test(Nihai_Veri_Seti$valence)
shapiro_valence

# Tempo has " W = 0.98698 " and " p value = 0.000000000000005692 ". So even " W " support for normality, " p-value " is so small that we reject the normality.
shapiro_tempo <- shapiro.test(Nihai_Veri_Seti$tempo)
shapiro_tempo



hist(Nihai_Veri_Seti$danceability, main = "Danceability Distribution",  xlab = "Danceability")
hist(Nihai_Veri_Seti$energy, main = "Energy Distribution",  xlab = "Energy")
hist(Nihai_Veri_Seti$valence, main = "Valence Distribution", xlab = "Valence")
hist(Nihai_Veri_Seti$tempo, main = "Tempo Distribution",  xlab = "Tempo")


# --------------------------------------------------------------------------------------------------------------------------------------------------


# Kolmogorov-Smirnov test for danceability.
ks.test(jitter(Nihai_Veri_Seti$danceability), "pnorm", mean=mean(Nihai_Veri_Seti$danceability), sd=sd(Nihai_Veri_Seti$danceability))

# Kolmogorov-Smirnov test for energy.
ks.test(jitter(Nihai_Veri_Seti$energy), "pnorm", mean=mean(Nihai_Veri_Seti$energy), sd=sd(Nihai_Veri_Seti$energy))

# Kolmogorov-Smirnov test for valence.
ks.test(jitter(Nihai_Veri_Seti$valence), "pnorm", mean=mean(Nihai_Veri_Seti$valence), sd=sd(Nihai_Veri_Seti$valence))

# Kolmogorov-Smirnov test for tempo.
ks.test(jitter(Nihai_Veri_Seti$tempo), "pnorm", mean=mean(Nihai_Veri_Seti$tempo), sd=sd(Nihai_Veri_Seti$tempo))


danceability_jittered <- jitter(Nihai_Veri_Seti$danceability)

energy_jittered <- jitter(Nihai_Veri_Seti$energy)

valence_jittered <- jitter(Nihai_Veri_Seti$valence)

tempo_jittered <- jitter(Nihai_Veri_Seti$tempo)

par(mfrow = c(2, 2))

hist(danceability_jittered, main = "Danceability Distribution (Jittered)", xlab = "Danceability")
hist(energy_jittered, main = "Energy Distribution (Jittered)", xlab = "Energy")
hist(valence_jittered, main = "Valence Distribution (Jittered)", xlab = "Valence")
hist(tempo_jittered, main = "Tempo Distribution (Jittered)", xlab = "Tempo")




df <- na.omit(data.frame(popularity = Nihai_Veri_Seti$popularity,
                         danceability = Nihai_Veri_Seti$danceability,
                         energy = Nihai_Veri_Seti$energy,
                         valence = Nihai_Veri_Seti$valence,
                         tempo = Nihai_Veri_Seti$tempo))


r <- cor(df$popularity, df$danceability, method = "pearson")

if (r > 0.7) {
  cat("Strong positive association. (r =", r, ")\n")
} else if (r > 0.4) {
  cat("Moderate positive association. (r =", r, ")\n")
} else if (r > 0.1) {
  cat("Weak positive association. (r =", r, ")\n")
} else if (r < -0.7) {
  cat("Strong negative association. (r =", r, ")\n")
} else if (r < -0.4) {
  cat("Moderate negative association. (r =", r, ")\n")
} else if (r < -0.1) {
  cat("Weak negative association. (r =", r, ")\n")
} else {
  cat("No meaningful association. (r =", r, ")\n")
}




x <- cor(df$popularity, df$energy, method = "pearson")

y <- cor(df$popularity, df$valence, method = "pearson")
z <- cor(df$popularity, df$tempo, method = "pearson")

library(ggplot2)
ggplot(df, aes(x = popularity, y = danceability)) +
  geom_point() +
  geom_smooth(method = "lm") +
  labs(title = "Scatter Plot with Regression Line",
       x = "Popularity", y = "Danceability")

library(ggplot2)
ggplot(df, aes(x = popularity, y = energy)) +
  geom_point() +
  geom_smooth(method = "lm") +
  labs(title = "Scatter Plot with Regression Line",
       x = "Popularity", y = "Energy")

library(ggplot2)
ggplot(df, aes(x = popularity, y = valence)) +
  geom_point() +
  geom_smooth(method = "lm") +
  labs(title = "Scatter Plot with Regression Line",
       x = "Popularity", y = "Valence")

library(ggplot2)
ggplot(df, aes(x = popularity, y = tempo)) +
  geom_point() +
  geom_smooth(method = "lm") +
  labs(title = "Scatter Plot with Regression Line",
       x = "Popularity", y = "Tempo")




clean_popularity <- na.omit(Nihai_Veri_Seti$popularity)

pop_mean <- mean(clean_popularity)
pop_sd <- sd(clean_popularity)

hist(clean_popularity, breaks = 30, probability = TRUE,
     col = "lightgray", main = "Histogram + Normal line",
     xlab = "Popularity")

#real density curve
lines(density(clean_popularity), col = "red", lwd = 2)

#teorical normal histogram 
curve(dnorm(x, mean = pop_mean, sd = pop_sd),
      add = TRUE, col = "blue", lwd = 2, lty = 2)



# CLT 


set.seed(123)

sample_list <- c()

for (i in 1:1000) {
  sample <- sample(clean_popularity, size = 50, replace = TRUE)
  sample_list[i] <- mean(sample)
}

hist(sample_list, breaks = 30, col = "lightgreen",
     probability = TRUE,
     main = "Central Limit Theorem: Distribution of Sample Means",
     xlab = "Sample Means")

curve(dnorm(x, mean = mean(sample_list), sd = sd(sample_list)), 
      add = TRUE, col = "red", lwd = 2, lty = 2)

lines(density(sample_list), col = "blue", lwd = 2)



# t-test 



popularity <- na.omit(as.numeric(Nihai_Veri_Seti$popularity))

set.seed(123)
sample_pop <- sample(popularity, size = 100, replace = FALSE)

t.test(sample_pop, mu = mean(popularity))


#confidence interval for means

clean_popularity <- na.omit(Nihai_Veri_Seti$popularity)

pop_mean <- mean(clean_popularity)
pop_sd <- sd(clean_popularity)

n <- length(clean_popularity)
degrees_of_freedom <- n-1 

z_value <- qnorm(0.975)
margin_of_error <- z_value * (pop_mean / sqrt(n))
lower_z <- pop_mean - margin_of_error
upper_z <- pop_mean + margin_of_error

cat("confidence interval for mean of popularity: [", round(lower_z, 2), ",", round(upper_z, 2), "]\n")



#chi-square test 


set.seed(123)
sample_pop <- sample(popularity, size = 100)

pop_cat <- cut(sample_pop,
               breaks = c(-Inf, 39, 69, Inf),
               labels = c("Low", "Medium", "High"))

observed <- table(pop_cat)

expected_prop <- c(1/3, 1/3, 1/3)

chisq.test(observed, p = expected_prop)


#confidence interval for proportions 


popularity <- na.omit(as.numeric(Nihai_Veri_Seti$popularity))


success <- sum(popularity >= 60)
n <- length(na.omit(popularity))
p_hat <- success / n

z <- qnorm(0.975)


lower <- p_hat - margin_of_error
upper <- p_hat + margin_of_error

cat("confidence interval for proportions for 95%  : [", round(lower, 3), ",", round(upper, 3), "]\n")

# 7.1 Traditional (Critical‑Value) Method 


cutoff <- mean(df$danceability, na.rm = TRUE)
high   <- df[df$danceability > cutoff, ]
low    <- df[df$danceability <= cutoff, ]
welch  <- t.test(high$popularity, low$popularity, var.equal = FALSE)
print(welch)
t_obs  <- welch$statistic
crit   <- qt(0.975, welch$parameter)
cat("|t| =", round(abs(t_obs), 3), "  t_crit =", round(crit, 3), "\n")

# 7.2  p-Value Method 

welch <- t.test(high$popularity, low$popularity, var.equal = FALSE)
p_val <- welch$p.value
cat("p-value =", format(p_val, scientific = TRUE), "\n")

# 7.3 Confidence-Interval Method 


ci <- welch$conf.int
cat("95% CI for mean difference:", round(ci[1], 3), "to", round(ci[2], 3), "\n")

# 7.4.1 One-Sample t-Test 


one_t <- t.test(df$popularity, mu = 50)
one_t

# 7.4.2 Independent t-Test 


high <- df[df$danceability > cutoff, ]
low  <- df[df$danceability <= cutoff, ]
ind_t <- t.test(high$popularity, low$popularity, var.equal = FALSE)
ind_t

# 8.1 Difference Between Two Means


pop_group   <- ifelse(df$popularity > 60, "High", "Low")
diff_means  <- t.test(danceability ~ pop_group, data = df, var.equal = FALSE)
diff_means


# 8.2 Difference in Variances


var_dance <- var.test(danceability ~ pop_group, data = df)
print(var_dance)


# 8.3 Proportion Test


prop.test(c(161, 91), c(1612, 1388), correct = FALSE)


# 9.1 Correlation Analysis 


features <- c("danceability", "energy", "valence", "tempo")
cor_tab <- do.call(rbind, lapply(features, function(v) {
  ct <- cor.test(df[[v]], df$popularity)
  data.frame(Feature = v, r = round(ct$estimate, 3), p = signif(ct$p.value, 3))
}))
print(cor_tab)



# 9.2 Regression Analysis 


model <- lm(popularity ~ danceability + energy + valence + tempo, data = df)
summary(model)



# Regression Analysis


model    <- lm(popularity ~ danceability + energy + valence + tempo, data = df)
summary(model)

new_song <- data.frame(danceability = 0.80,
                       energy       = 0.60,
                       valence      = 0.70,
                       tempo        = 120)
predict(model, new_song, interval = "prediction")






# data filtering
subset_data <- subset(Nihai_Veri_Seti, popularity > 0)
filtered_data <- subset_data %>%
  group_by(track_genre) %>%
  filter(n() >= 30) %>%
  ungroup()

# One-ay ANOVA test 
anova_result <- aov(popularity ~ track_genre, data = filtered_data)
summary(anova_result)

# show result
print(anova_result)

# Tukey test
tukey_result <- TukeyHSD(anova_result)
print(tukey_result)

# Making Boxplot
boxplot(popularity ~ track_genre,
        data = filtered_data,
        main = "Popularity vs Genre",
        xlab = "Genre",
        ylab = "Popularity",
        col = "lightblue",
        las = 2,
        cex.axis = 0.8)


# explicit is a factor or not, make be sure
filtered_data$explicit <- as.factor(filtered_data$explicit)

# Two-way Anova
two_way_model <- aov(popularity ~ track_genre * explicit, data = filtered_data)
summary(two_way_model)

# explicit is a factor or not, make be sure
filtered_data$explicit <- as.factor(filtered_data$explicit)

# Two-way Anova
two_way_model <- aov(popularity ~ track_genre * explicit, data = filtered_data)
summary(two_way_model)

print(two_way_model)


kruskal_result <- kruskal.test(popularity ~ track_genre, data = filtered_data)

print(kruskal_result)



library(randtests)

# True = if above mean, False = if below mean
popularity_mean <- mean(filtered_data$popularity)
above_mean <- as.numeric(filtered_data$popularity > popularity_mean)

# Running Wald-Wolfowitz
runs.test(above_mean)


library(BSDA)

# Sign Test
BSDA::SIGN.test(filtered_data$popularity, md = 60)



wilcox.test(filtered_data$popularity, mu = 60, alternative = "two.sided", paired = FALSE)


# Chi-Square Goodness-of-Fit Test


obs <- table(df$explicit)
chisq.test(obs, p = c(0.5, 0.5))


# Chi-Square Test of Independence


df$pop_group  <- ifelse(df$popularity > 60, "High", "Low")
df$high_dance <- df$danceability > mean(df$danceability, na.rm = TRUE)
ct <- table(df$pop_group, df$high_dance)
chisq.test(ct)




library(car)

# homogeneity of variance
levene_result <- leveneTest(popularity ~ track_genre, data = filtered_data)
print(levene_result)


# Shapiro-Wilk Test
shapiro.test(filtered_data$popularity)

# Histogram and Q-Q Plot
hist(filtered_data$popularity, main = "Histogram of Popularity", col = "lightblue")
qqnorm(filtered_data$popularity)
qqline(filtered_data$popularity)








