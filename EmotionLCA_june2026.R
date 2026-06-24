### Epistemic emotions in STEM classrooms: LCA ###
### June 22, 2026 ###
### Carly Busch ###

#### load data and libraries ####
library(dplyr)
library(tidyr)
library(stringr)
library(forcats)
library(ggplot2)
library(tidySEM)
library(OpenMx)
library(lavaan)
library(semTools)

data <- read.csv("emotionlca_data_deid.csv")
lcadata <- read.csv("emolca_combodata_deid_22jun26.csv")
instructordata <- read.csv("emolca_instructordata_deid_22jun26.csv")


#### demographic summary ####
demo_grps <- c("Year", "International_Student", "Parent_Education", "Race", "Gender")

demo_tbl  <-do.call(rbind,lapply(demo_grps,
                                 function(x){
                                   tmp<-as.data.frame(
                                     table(lcadata[[x]]))
                                   colnames(tmp) <- c("identity", "count")
                                   tmp$demo<-x
                                   tmp <- tmp |> arrange(desc(count))
                                   tmp$pct <- tmp$count/sum(tmp$count)
                                   return(tmp)
                                 }))
demo_tbl <- demo_tbl |> dplyr::select(demo, everything())
demo_tbl$pct <- round(demo_tbl$pct, 4)

#### Fig: distribution of all 7 epistemic emotions ####
df <- data |> dplyr::select(c(Curious, Excited, Confused, Anxious, Frustrated, Bored, Surprised))
df$Curious <- as.ordered(df$Curious)
df$Excited <- as.ordered(df$Excited)
df$Confused <- as.ordered(df$Confused)
df$Anxious <- as.ordered(df$Anxious)
df$Frustrated <- as.ordered(df$Frustrated)
df$Bored <- as.ordered(df$Bored)
df$Surprised <- as.ordered(df$Surprised)
df <- df |> filter(complete.cases(df))

df_plot <- df
names(df_plot) <- paste0("Value.", names(df_plot))
df_plot <- reshape(df_plot, varying = names(df_plot), direction = "long")

fig2 <- df_plot |>
  ggplot(aes(x=Value)) +
  geom_bar() +
  scale_y_continuous(limits = c(0,3050), expand = c(0,0)) +
  facet_wrap(~time, scales = "free", nrow = 2) +
  labs(x="Response", y="Participants (n)") +
  theme_classic() +
  theme(text = element_text(family="Helvetica", color = "black", size = 8),
        panel.border = element_rect(color = "black",
                                    fill = NA,
                                    linewidth = 0.5),
        strip.background = element_blank(),
        strip.text = element_text(family="Helvetica", color = "black", size = 10))

fig2

######## RQ1: Are there different epistemic emotion profiles that students experience during class and if so, what are they? ########
#### latent class analysis: all 7 emotions ####

#create dataset with just emotion data
df <- data |> dplyr::select(c(Curious, Excited, Confused, Anxious, Frustrated, Bored, Surprised))
head(df)

df$Curious <- as.ordered(df$Curious)
df$Excited <- as.ordered(df$Excited)
df$Confused <- as.ordered(df$Confused)
df$Anxious <- as.ordered(df$Anxious)
df$Frustrated <- as.ordered(df$Frustrated)
df$Bored <- as.ordered(df$Bored)
df$Surprised <- as.ordered(df$Surprised)

#descriptives for the data set
desc <- tidySEM::descriptives(df)
desc <- desc[, c("name", "type", "n", "missing", "unique", "mode",
                 "mode_value", "v")]
desc

#complete cases only
df <- df |> filter(complete.cases(df))

# #set seed for reproducibility; determine classes based on number of responses
# set.seed(123)
# res <- tidySEM::mx_lca(data = df, classes = 1:5) #this takes many hours; save the output to avoid repeatedly running
# saveRDS(res, file = "emolca_may20")

#load previously run lca results
res <- readRDS(file = "emolca_may20")

#Van Lissa SMART-LCA paper has recommendations for what to report of model fit
fit <- table_fit(res)
fit[, c("Name", "LL", "n", "Parameters", "BIC", "Entropy", "prob_min",
        "n_min", "np_ratio", "np_local")]
lca_fit <- fit[, c("Name", "LL", "Parameters", "BIC", "Entropy", "prob_min",
                   "n_min")]

plot(fit)

#4-class solution as best fit
res_final <- res[[4]]

tab <- table_prob(res_final)
reshape(tab, direction = "wide", v.names = "Probability", timevar = "group",
        idvar = c("Variable", "Category"))
plot_prob(res_final)

#### correlation between indicator variables ####
emotions <- c("Curious", "Excited", "Surprised", "Confused", "Bored", "Anxious", "Frustrated")

cor_output <- do.call(rbind, lapply(emotions, function(y){
  tmp2 <- do.call(rbind, lapply(emotions, function(x){
    tmp <- cor.test(data[[x]], data[[y]], method = "spearman")
    rho <- tmp$estimate
    pval <- tmp$p.value
    tmp3 <- as.data.frame(cbind(rho, pval))
    rownames(tmp3) <- NULL
    tmp3$emotion1 <- x
    tmp3$emotion2 <- y
    tmp3 <- tmp3 |> dplyr::select(emotion1, emotion2, rho, pval)
    return(tmp3)
  }))
  return(tmp2)
}))

cor_output <- cor_output |> filter(emotion1 != emotion2)
cor_output |> filter(rho>.5) |> filter(pval<.05)

#### latent profile analysis ####
#create dataset with just emotion data
df_adj <- data |> dplyr::select(c(cur_exc, conf_anx_frus, Bored, Surprised))
head(df_adj)

#descriptives for the data set
desc <- tidySEM::descriptives(df_adj)
desc <- desc[, c("name", "type", "n", "missing", "unique", "mode",
                 "mode_value", "v")]
desc

df_adj <- df_adj |> filter(complete.cases(df_adj))


#histograms of counts for each emotion x response
df_plot <- df_adj
names(df_plot) <- paste0("Value.", names(df_plot))
df_plot <- reshape(df_plot, varying = names(df_plot), direction = "long")
ggplot(df_plot, aes(x = Value)) + geom_bar() + facet_wrap(~time,
                                                          scales = "free") + theme_bw()

#set seed for reproducibility; determine classes based on number of responses
# set.seed(123)
# res_adj <- tidySEM::mx_profiles(data = df_adj, classes = 1:5,
#                                 variances = c("equal","varying"),
#                                 covariances = c("zero", "equal", "varying"),
#                                 expand_grid = TRUE)
# saveRDS(res_adj, file = "emoadj_lpa_may21")

res_adj <- readRDS(file = "emoadj_lpa_may21") 

#Van Lissa SMART-LCA paper has recommendations for what to report of model fit
fit <- table_fit(res_adj)
fit[, c("Name", "LL", "Parameters", "BIC", "Entropy",
        "prob_min", "n_min", "np_ratio", "np_local")]

fit_tbls2<-fit[, c("Name", "LL", "Parameters", "BIC", "Entropy",
                   "prob_min", "n_min")]


#drop models with < 10% of cases in the smallest class
fit <- fit[!fit$n_min < 0.1, ]

plot(fit) + theme(axis.text.x = element_text(angle = 90, vjust = 0.5,
                                             hjust = 1))

res_bic <- res_adj[["free var 4"]]
cp <- class_prob(res_bic)
results <- table_results(res_bic, columns = c("label", "est",
                                              "std_est"))
results

figs1 <- plot_density(res_bic)
plot_profiles(res_bic)
figs1

#### abbreviated latent class analysis (5 emotions) ####
#create dataset with just emotion data; dropping excited and frustrated
df_abbv <- data |> dplyr::select(c(Curious, Confused, Anxious, Bored, Surprised))
head(df_abbv)

df_abbv$Curious <- as.ordered(df_abbv$Curious)
df_abbv$Confused <- as.ordered(df_abbv$Confused)
df_abbv$Anxious <- as.ordered(df_abbv$Anxious)
df_abbv$Bored <- as.ordered(df_abbv$Bored)
df_abbv$Surprised <- as.ordered(df_abbv$Surprised)

#descriptives for the data set
desc <- tidySEM::descriptives(df_abbv)
desc <- desc[, c("name", "type", "n", "missing", "unique", "mode",
                 "mode_value", "v")]
desc

#complete cases only
df_abbv <- df_abbv |> filter(complete.cases(df_abbv))

# #set seed for reproducibility; determine classes based on number of responses
# set.seed(123)
# res_drop <- tidySEM::mx_lca(data = df_abbv, classes = 1:5) #this takes many hours; save the output to avoid repeatedly running
# saveRDS(res_drop, file = "emolca_abridged_may21")

res_drop <- readRDS(file = "emolca_abridged_may21")

#Van Lissa SMART-LCA paper has recommendations for what to report of model fit
fit <- table_fit(res_drop)
fit[, c("Name", "LL", "n", "Parameters", "BIC", "Entropy", "prob_min",
        "n_min", "np_ratio", "np_local")]

fit_tbls3 <- fit[, c("Name", "LL", "n", "Parameters", "BIC", "Entropy", "prob_min",
                     "n_min")]

plot(fit)

#### differential item functioning ####
library(difR) 

#based on gender
datadif <- data |> dplyr::select(c(STU_ID, Gender, Curious, Excited, Confused, Anxious, Frustrated, Bored, Surprised))
datadif$Curious <- as.numeric(datadif$Curious)
datadif$Excited <- as.numeric(datadif$Excited)
datadif$Confused <- as.numeric(datadif$Confused)
datadif$Anxious <- as.numeric(datadif$Anxious)
datadif$Frustrated <- as.numeric(datadif$Frustrated)
datadif$Bored <- as.numeric(datadif$Bored)
datadif$Surprised <- as.numeric(datadif$Surprised)

datadif$gender2 <- NA
datadif[str_detect(datadif$Gender, regex("Female")) &
          !is.na(datadif$Gender),]$gender2 <- "female"
datadif[str_detect(datadif$Gender, regex("Male")) &
          !is.na(datadif$Gender),]$gender2 <- "male"
datadif <- datadif[complete.cases(datadif) == T,]
datadif$Gender <- NULL

difMantel.poly(datadif[,c(2:8)], datadif$gender2, focal.name = "female", ref.name = "male",
               match = "score", sig.level = 0.05,
               purify = FALSE, max.iter = 10)

#effect sizes via deltaMH = -2.35log(Psi_hat)
-2.35*log(difMantel.poly(datadif[,c(2:8)], datadif$gender2, focal.name = "female", ref.name = "male",
                         match = "score", sig.level = 0.05,
                         purify = FALSE, max.iter = 10)$Psi_hat)

#based on genstat
datadif <- data |> dplyr::select(c(STU_ID, Parent_Education, Curious, Excited, Confused, Anxious, Frustrated, Bored, Surprised))
datadif$Curious <- as.numeric(datadif$Curious)
datadif$Excited <- as.numeric(datadif$Excited)
datadif$Confused <- as.numeric(datadif$Confused)
datadif$Anxious <- as.numeric(datadif$Anxious)
datadif$Frustrated <- as.numeric(datadif$Frustrated)
datadif$Bored <- as.numeric(datadif$Bored)
datadif$Surprised <- as.numeric(datadif$Surprised)

datadif$genstat <- NA
datadif[str_detect(datadif$Parent_Education, regex("Associate")) &
          !is.na(datadif$Parent_Education),]$genstat <- "fgen"
datadif[str_detect(datadif$Parent_Education, regex("Elementary")) &
          !is.na(datadif$Parent_Education),]$genstat <- "fgen"
datadif[str_detect(datadif$Parent_Education, regex("Some")) &
          !is.na(datadif$Parent_Education),]$genstat <- "fgen"
datadif[str_detect(datadif$Parent_Education, regex("Technical")) &
          !is.na(datadif$Parent_Education),]$genstat <- "fgen"

datadif[str_detect(datadif$Parent_Education, regex("Bachelor's")) &
          !is.na(datadif$Parent_Education),]$genstat <- "continuing"
datadif[str_detect(datadif$Parent_Education, regex("Doctorate")) &
          !is.na(datadif$Parent_Education),]$genstat <- "continuing"
datadif[str_detect(datadif$Parent_Education, regex("Master's")) &
          !is.na(datadif$Parent_Education),]$genstat <- "continuing"
datadif[str_detect(datadif$Parent_Education, regex("Professional")) &
          !is.na(datadif$Parent_Education),]$genstat <- "continuing"

datadif <- datadif[complete.cases(datadif) == T,]
datadif$Parent_Education <- NULL

difMantel.poly(datadif[,c(2:8)], datadif$genstat, focal.name = "fgen", ref.name = "continuing",
               match = "score", sig.level = 0.05,
               purify = FALSE, max.iter = 10)

#effect sizes via deltaMH = -2.35log(Psi_hat)
-2.35*log(difMantel.poly(datadif[,c(2:8)], datadif$genstat, focal.name = "fgen", ref.name = "continuing",
                         match = "score", sig.level = 0.05,
                         purify = FALSE, max.iter = 10)$Psi_hat)

#### calculating weighted means #### 
weight_df <- reshape(tab, direction = "wide", v.names = "Probability", timevar = "group",
                     idvar = c("Variable", "Category")) |> as.data.frame()

head(weight_df)

emotions <- c("Curious", "Excited", "Surprised", "Confused",
              "Anxious", "Bored", "Frustrated")

class1 <- do.call(rbind, lapply(emotions, function(x){
  tmp <- cbind("class1",
               sum(1*weight_df[weight_df$Variable == x & weight_df$Category == 1,]$Probability.class1,
                   2*weight_df[weight_df$Variable == x & weight_df$Category == 2,]$Probability.class1,
                   3*weight_df[weight_df$Variable == x & weight_df$Category == 3,]$Probability.class1,
                   4*weight_df[weight_df$Variable == x & weight_df$Category == 4,]$Probability.class1,
                   5*weight_df[weight_df$Variable == x & weight_df$Category == 5,]$Probability.class1)) |> 
    as.data.frame()
  colnames(tmp) <- c("class", "value")
  tmp$emotion <- x
  tmp$value <- as.numeric(tmp$value)
  tmp <- tmp |> dplyr::select(emotion, class, value)
  return(tmp)
}))

class2 <- do.call(rbind, lapply(emotions, function(x){
  tmp <- cbind("class2",
               sum(1*weight_df[weight_df$Variable == x & weight_df$Category == 1,]$Probability.class2,
                   2*weight_df[weight_df$Variable == x & weight_df$Category == 2,]$Probability.class2,
                   3*weight_df[weight_df$Variable == x & weight_df$Category == 3,]$Probability.class2,
                   4*weight_df[weight_df$Variable == x & weight_df$Category == 4,]$Probability.class2,
                   5*weight_df[weight_df$Variable == x & weight_df$Category == 5,]$Probability.class2)) |> 
    as.data.frame()
  colnames(tmp) <- c("class", "value")
  tmp$emotion <- x
  tmp$value <- as.numeric(tmp$value)
  tmp <- tmp |> dplyr::select(emotion, class, value)
  return(tmp)
}))

class3 <- do.call(rbind, lapply(emotions, function(x){
  tmp <- cbind("class3",
               sum(1*weight_df[weight_df$Variable == x & weight_df$Category == 1,]$Probability.class3,
                   2*weight_df[weight_df$Variable == x & weight_df$Category == 2,]$Probability.class3,
                   3*weight_df[weight_df$Variable == x & weight_df$Category == 3,]$Probability.class3,
                   4*weight_df[weight_df$Variable == x & weight_df$Category == 4,]$Probability.class3,
                   5*weight_df[weight_df$Variable == x & weight_df$Category == 5,]$Probability.class3)) |> 
    as.data.frame()
  colnames(tmp) <- c("class", "value")
  tmp$emotion <- x
  tmp$value <- as.numeric(tmp$value)
  tmp <- tmp |> dplyr::select(emotion, class, value)
  return(tmp)
}))

class4 <- do.call(rbind, lapply(emotions, function(x){
  tmp <- cbind("class4",
               sum(1*weight_df[weight_df$Variable == x & weight_df$Category == 1,]$Probability.class4,
                   2*weight_df[weight_df$Variable == x & weight_df$Category == 2,]$Probability.class4,
                   3*weight_df[weight_df$Variable == x & weight_df$Category == 3,]$Probability.class4,
                   4*weight_df[weight_df$Variable == x & weight_df$Category == 4,]$Probability.class4,
                   5*weight_df[weight_df$Variable == x & weight_df$Category == 5,]$Probability.class4)) |> 
    as.data.frame()
  colnames(tmp) <- c("class", "value")
  tmp$emotion <- x
  tmp$value <- as.numeric(tmp$value)
  tmp <- tmp |> dplyr::select(emotion, class, value)
  return(tmp)
}))

weighted_classmean <- rbind(class1, class2, class3, class4)

weighted_classmean$overall_mean <- NA
weighted_classmean[weighted_classmean$emotion == "Anxious",]$overall_mean <- mean(as.numeric(df$Anxious), na.rm = T)
weighted_classmean[weighted_classmean$emotion == "Bored",]$overall_mean <- mean(as.numeric(df$Bored), na.rm = T)
weighted_classmean[weighted_classmean$emotion == "Confused",]$overall_mean <- mean(as.numeric(df$Confused), na.rm = T)
weighted_classmean[weighted_classmean$emotion == "Curious",]$overall_mean <- mean(as.numeric(df$Curious), na.rm = T)
weighted_classmean[weighted_classmean$emotion == "Excited",]$overall_mean <- mean(as.numeric(df$Excited), na.rm = T)
weighted_classmean[weighted_classmean$emotion == "Frustrated",]$overall_mean <- mean(as.numeric(df$Frustrated), na.rm = T)
weighted_classmean[weighted_classmean$emotion == "Surprised",]$overall_mean <- mean(as.numeric(df$Surprised), na.rm = T)

#### Fig: emotion profile overview ####

fig3_a <- plot_prob(res_final) +
  scale_x_discrete(limits = c("Anxious", "Confused", "Frustrated", "Bored", "Curious", "Excited", "Surprised")) +
  labs(x = "Emotion", y = "Probability", fill = "Response") +
  facet_wrap(~factor(group, levels = c("class1", "class4", "class3", "class2")), nrow = 1,
             labeller = as_labeller(c(class1='Activated emoters\n(n=2232)',
                                      class2='Negative emoters\n(n=1034)',
                                      class3='Low emoters\n(n=1668)',
                                      class4='Positive emoters\n(n=1783)'))) +
  theme(text = element_text(family="Helvetica", color = "black", size = 8),
        strip.background = element_blank(),
        strip.text = element_text(family="Helvetica", color = "black", size = 8, face = "bold"),
        legend.position = "bottom",
        axis.title.x = element_blank(),
        axis.text.x = element_text(family="Helvetica", color = "black", size = 6, angle = 45, hjust = 1),
        legend.box.spacing = unit(0, "cm"))

fig3_a

fig3_b <- weighted_classmean |>
  mutate(emotion = factor(emotion, levels = c("Anxious", "Confused", "Frustrated", "Bored", "Curious", "Excited", "Surprised"))) |>
  ggplot() +
  geom_col(aes(x = emotion, y = value-1), color = "black", fill = "gray75", linewidth = 0.25) +
  scale_y_continuous(breaks = seq(0, 4, by=1), limits = c(0,4),
                     labels = c("not at\nall (1)", "very\nlittle (2)", "moderate\n(3)",
                                "strong\n(4)", "very\nstrong (5)")) +
  labs(x = "Emotion", y = "Response") +
  geom_point(aes(x = emotion, y = overall_mean-1), color = "dodgerblue4", fill = "dodgerblue1", shape = 23) +
  geom_hline(aes(yintercept=2), color="firebrick", linetype = 5, linewidth = 0.25) +
  geom_text(aes(x = emotion, y = value - 0.87, label = round(value, 2)), size = 2, fontface = "bold") +
  facet_wrap(~factor(class, levels = c("class1", "class4", "class3", "class2")), nrow = 1,
             labeller = as_labeller(c(class1='Activated emoters\n(n=2232)',
                                      class2='Negative emoters\n(n=1034)',
                                      class3='Low emoters\n(n=1668)',
                                      class4='Positive emoters\n(n=1783)'))) +
  theme_classic() +
  theme(text = element_text(family="Helvetica", color = "black", size = 8),
        strip.background = element_blank(),
        strip.text = element_blank(),
        panel.border = element_rect(color = "black",
                                    fill = NA,
                                    linewidth = 0.5),
        axis.text.x = element_text(family="Helvetica", color = "black", size = 6, angle = 45, hjust = 1))

fig3_b

fig3 <- ggpubr::ggarrange(fig3_a, fig3_b, ncol = 1, labels = c("a.", "b."), font.label = list(family = "Helvetica",
                                                                                              color = "black", size = 8,
                                                                                              face = "bold"))
fig3

######## RQ2: To what extent are these emotional profiles related to student engagement and course performance? ########
#### engagement confirmatory factor analysis ####
engage <- ' Engagement =~  Engagement_1 + Engagement_2 + Engagement_3 + Engagement_4 + Engagement_5 + Engagement_6 + Engagement_7 + Engagement_8'
base <- cfa(engage, data = lcadata)
summary(base, fit.measures = TRUE, standardized = TRUE)

engage <- ' Engagement =~  Engagement_1 + Engagement_2 + Engagement_3 + Engagement_4 + Engagement_5 + Engagement_7 + Engagement_8'
base <- cfa(engage, data = lcadata)
summary(base, fit.measures = TRUE, standardized = TRUE)

engage <- ' Engagement =~  Engagement_1 + Engagement_2 + Engagement_3 + Engagement_4 + Engagement_7 + Engagement_8'
base <- cfa(engage, data = lcadata)
summary(base, fit.measures = TRUE, standardized = TRUE)

engage <- ' Engagement =~  Engagement_1 + Engagement_2 + Engagement_3 + Engagement_4 + Engagement_8'
base <- cfa(engage, data = lcadata)
summary(base, fit.measures = TRUE, standardized = TRUE)

engage <- ' Engagement =~  Engagement_1 + Engagement_2 + Engagement_3 + Engagement_4'
base <- cfa(engage, data = lcadata)
summary(base, fit.measures = TRUE, standardized = TRUE)

#### engagement measurement invariance ####
MI_test <- function(construct, data) {
  groups <- list(
    profile = list(data = lcadata, var = "profile_name"))
  
  results <- list()
  
  for (group_name in names(groups)) {
    group_data <- groups[[group_name]]$data
    group_var <- groups[[group_name]]$var
    
    BaselineFit <- cfa(construct, data = group_data, group = group_var)
    MetricIM <- cfa(construct, data = group_data, group = group_var, group.equal = "loadings")
    ScalarIM <- cfa(construct, data = group_data, group = group_var, group.equal = c("loadings", "intercepts"))
    
    results[[group_name]] <- lavTestLRT(BaselineFit, MetricIM, ScalarIM)
    
  }
  
  return(results)  
}

MI_test(engage)

#### engagement summary statistics ####
lcadata[lcadata$profile_name == "positive_emoter",]$engagement14 |> mean(na.rm=T)
lcadata[lcadata$profile_name == "positive_emoter",]$engagement14 |> sd(na.rm=T)

lcadata[lcadata$profile_name == "activated_emoter",]$engagement14 |> mean(na.rm=T)
lcadata[lcadata$profile_name == "activated_emoter",]$engagement14 |> sd(na.rm=T)

lcadata[lcadata$profile_name == "low_emoter",]$engagement14 |> mean(na.rm=T)
lcadata[lcadata$profile_name == "low_emoter",]$engagement14 |> sd(na.rm=T)

lcadata[lcadata$profile_name == "negative_emoter",]$engagement14 |> mean(na.rm=T)
lcadata[lcadata$profile_name == "negative_emoter",]$engagement14 |> sd(na.rm=T)

#### BCH auxiliary analysis: engagement ####
aux_engage <- BCH(res_final, data = data[rownames(data) %in% rownames(df),]$engagement14) #Engage_Avg_Adj used initially
lr_test(aux_engage)
table_results(aux_engage)

#### Regression: engagement ####
lcadata$profile_name <- factor(lcadata$profile_name, 
                                  levels = c("negative_emoter", "positive_emoter", "low_emoter", "activated_emoter"))
lcadata$profile_name <- relevel(lcadata$profile_name, ref = "positive_emoter")

engage_reg <- as.data.frame(summary(lmerTest::lmer(engagement14 ~  profile_name + prob_error + (1|pseudonym), data = lcadata))$coefficients)

colnames(engage_reg) <- c("est", "se", "df", "tval", "pval")
engage_reg$predictor <- rownames(engage_reg)
rownames(engage_reg) <- NULL
engage_reg <- engage_reg |> dplyr::select(predictor, everything())

#### grades summary statistics ####
grade_descriptives <- matrix(data=NA, nrow=4, ncol=8) |> as.data.frame()
rownames(grade_descriptives) <- c("activated", "positive", "low", "negative")
colnames(grade_descriptives) <- c("exam_mean", "exam_sd", "exam_min", "exam_max",
                                  "final_mean", "final_sd", "final_min", "final_max")

grade_descriptives[1,1] <- lcadata[lcadata$profile_name == "activated_emoter",]$z_aveExam |> mean(na.rm=T)
grade_descriptives[1,2] <- lcadata[lcadata$profile_name == "activated_emoter",]$z_aveExam |> sd(na.rm=T)
grade_descriptives[1,3] <- lcadata[lcadata$profile_name == "activated_emoter",]$z_aveExam |> min(na.rm=T)
grade_descriptives[1,4] <- lcadata[lcadata$profile_name == "activated_emoter",]$z_aveExam |> max(na.rm=T)

grade_descriptives[1,5] <- lcadata[lcadata$profile_name == "activated_emoter",]$z_FinalGrade |> mean(na.rm=T)
grade_descriptives[1,6] <- lcadata[lcadata$profile_name == "activated_emoter",]$z_FinalGrade |> sd(na.rm=T)
grade_descriptives[1,7] <- lcadata[lcadata$profile_name == "activated_emoter",]$z_FinalGrade |> min(na.rm=T)
grade_descriptives[1,8] <- lcadata[lcadata$profile_name == "activated_emoter",]$z_FinalGrade |> max(na.rm=T)

grade_descriptives[2,1] <- lcadata[lcadata$profile_name == "positive_emoter",]$z_aveExam |> mean(na.rm=T)
grade_descriptives[2,2] <- lcadata[lcadata$profile_name == "positive_emoter",]$z_aveExam |> sd(na.rm=T)
grade_descriptives[2,3] <- lcadata[lcadata$profile_name == "positive_emoter",]$z_aveExam |> min(na.rm=T)
grade_descriptives[2,4] <- lcadata[lcadata$profile_name == "positive_emoter",]$z_aveExam |> max(na.rm=T)

grade_descriptives[2,5] <- lcadata[lcadata$profile_name == "positive_emoter",]$z_FinalGrade |> mean(na.rm=T)
grade_descriptives[2,6] <- lcadata[lcadata$profile_name == "positive_emoter",]$z_FinalGrade |> sd(na.rm=T)
grade_descriptives[2,7] <- lcadata[lcadata$profile_name == "positive_emoter",]$z_FinalGrade |> min(na.rm=T)
grade_descriptives[2,8] <- lcadata[lcadata$profile_name == "positive_emoter",]$z_FinalGrade |> max(na.rm=T)

grade_descriptives[3,1] <- lcadata[lcadata$profile_name == "low_emoter",]$z_aveExam |> mean(na.rm=T)
grade_descriptives[3,2] <- lcadata[lcadata$profile_name == "low_emoter",]$z_aveExam |> sd(na.rm=T)
grade_descriptives[3,3] <- lcadata[lcadata$profile_name == "low_emoter",]$z_aveExam |> min(na.rm=T)
grade_descriptives[3,4] <- lcadata[lcadata$profile_name == "low_emoter",]$z_aveExam |> max(na.rm=T)

grade_descriptives[3,5] <- lcadata[lcadata$profile_name == "low_emoter",]$z_FinalGrade |> mean(na.rm=T)
grade_descriptives[3,6] <- lcadata[lcadata$profile_name == "low_emoter",]$z_FinalGrade |> sd(na.rm=T)
grade_descriptives[3,7] <- lcadata[lcadata$profile_name == "low_emoter",]$z_FinalGrade |> min(na.rm=T)
grade_descriptives[3,8] <- lcadata[lcadata$profile_name == "low_emoter",]$z_FinalGrade |> max(na.rm=T)

grade_descriptives[4,1] <- lcadata[lcadata$profile_name == "negative_emoter",]$z_aveExam |> mean(na.rm=T)
grade_descriptives[4,2] <- lcadata[lcadata$profile_name == "negative_emoter",]$z_aveExam |> sd(na.rm=T)
grade_descriptives[4,3] <- lcadata[lcadata$profile_name == "negative_emoter",]$z_aveExam |> min(na.rm=T)
grade_descriptives[4,4] <- lcadata[lcadata$profile_name == "negative_emoter",]$z_aveExam |> max(na.rm=T)

grade_descriptives[4,5] <- lcadata[lcadata$profile_name == "negative_emoter",]$z_FinalGrade |> mean(na.rm=T)
grade_descriptives[4,6] <- lcadata[lcadata$profile_name == "negative_emoter",]$z_FinalGrade |> sd(na.rm=T)
grade_descriptives[4,7] <- lcadata[lcadata$profile_name == "negative_emoter",]$z_FinalGrade |> min(na.rm=T)
grade_descriptives[4,8] <- lcadata[lcadata$profile_name == "negative_emoter",]$z_FinalGrade |> max(na.rm=T)

#### BCH auxiliary analysis: exam grades ####
aux_exam <- BCH(res_final, data = data[rownames(data) %in% rownames(df),]$z_aveExam)
lr_test(aux_exam)
table_results(aux_exam)

#### Regression: exam grades ####
lcadata$profile_name <- factor(lcadata$profile_name, 
                               levels = c("negative_emoter", "positive_emoter", "low_emoter", "activated_emoter"))
lcadata$profile_name <- relevel(lcadata$profile_name, ref = "low_emoter")

exam_reg <- as.data.frame(summary(lm(z_aveExam ~  profile_name + prob_error, data = lcadata))$coefficients)

colnames(exam_reg) <- c("est", "se", "tval", "pval")
exam_reg$predictor <- rownames(exam_reg)
rownames(exam_reg) <- NULL
exam_reg <- exam_reg |> dplyr::select(predictor, everything())

#### BCH auxiliary analysis: final grades ####
aux_grade <- BCH(res_final, data = data[rownames(data) %in% rownames(df),]$z_FinalGrade)
lr_test(aux_grade)
table_results(aux_grade)

#### Regression: final grades ####
final_reg <- as.data.frame(summary(lm(z_FinalGrade ~  profile_name + prob_error, data = lcadata))$coefficients)

colnames(final_reg) <- c("est", "se", "tval", "pval")
final_reg$predictor <- rownames(final_reg)
rownames(final_reg) <- NULL
final_reg <- final_reg |> dplyr::select(predictor, everything())

#### Fig: profile x engagement & grades ####

fig4a <- lcadata |>
  filter(!is.na(engagement14)) |>
  ggplot(aes(y = engagement14, x = factor(profile_name, levels = c("negative_emoter", "low_emoter",
                                                                   "positive_emoter", "activated_emoter")))) +
  geom_point(position = "jitter", color = alpha("dodgerblue3", 0.1)) +
  see::geom_violinhalf(alpha = 0.5) +
  geom_boxplot(outliers = F, fill = "white", linewidth = 0.25, width = 0.1) +
  scale_x_discrete(labels=c('Negative\nemoters', 'Low\nemoters', 'Positive\nemoters', 'Activated\nemoters')) +
  scale_y_continuous(limits = c(0.75,6.25), breaks = seq(from = 1, to = 6)) +
  #  scale_color_manual(values = c("transparent", "gray")) +
  labs(x = "", y = "Engagement score") +
  theme_classic() +
  theme(text = element_text(family="Helvetica", color = "black", size = 8),
        panel.border = element_rect(color = "black",
                                    fill = NA,
                                    linewidth = 0.5),
        legend.position = "none") +
  coord_flip()

fig4a

fig4b <- lcadata |>
  filter(!is.na(z_aveExam)) |>
  ggplot(aes(y = z_aveExam, x = factor(profile_name, levels = c("negative_emoter", "low_emoter",
                                                                "positive_emoter", "activated_emoter")))) +
  geom_point(position = "jitter", color = alpha("dodgerblue3", 0.1)) +
  see::geom_violinhalf(alpha = 0.5) +
  geom_boxplot(outliers = F, fill = "white", linewidth = 0.25, width = 0.1) +
  scale_x_discrete(labels=c('Negative\nemoters', 'Low\nemoters', 'Positive\nemoters', 'Activated\nemoters')) +
  scale_y_continuous(limits = c(-9,2.25), breaks = seq(from = -9, to = 2)) +
  #  scale_color_manual(values = c("transparent", "gray")) +
  labs(x = "", y = "Average exam grade (z-score)") +
  theme_classic() +
  theme(text = element_text(family="Helvetica", color = "black", size = 8),
        panel.border = element_rect(color = "black",
                                    fill = NA,
                                    linewidth = 0.5),
        legend.position = "none") +
  coord_flip()

fig4b

fig4c <- lcadata |>
  filter(!is.na(z_FinalGrade)) |>
  ggplot(aes(y = z_FinalGrade, x = factor(profile_name, levels = c("negative_emoter", "low_emoter",
                                                                   "positive_emoter", "activated_emoter")))) +
  geom_point(position = "jitter", color = alpha("dodgerblue3", 0.1)) +
  
  see::geom_violinhalf(alpha = 0.5) +
  geom_boxplot(outliers = F, fill = "white", linewidth = 0.25, width = 0.1) +
  scale_x_discrete(labels=c('Negative\nemoters', 'Low\nemoters', 'Positive\nemoters', 'Activated\nemoters')) +
  scale_y_continuous(limits = c(-9,2.25), breaks = seq(from = -9, to = 2)) +
  #  scale_color_manual(values = c("transparent", "gray")) +
  labs(x = "", y = "Final grade (z-score)") +
  theme_classic() +
  theme(text = element_text(family="Helvetica", color = "black", size = 8),
        panel.border = element_rect(color = "black",
                                    fill = NA,
                                    linewidth = 0.5),
        legend.position = "none") +
  coord_flip()

fig4c

fig4_top <- ggpubr::ggarrange(fig4a, fig4b, ncol = 1, labels = c("a.", "b."), 
                              font.label = list(family = "Helvetica",
                                                color = "black", size = 8,
                                                face = "bold"))

fig4 <- ggpubr::ggarrange(fig4_top, fig4c, ncol = 1, labels = c("", "c."), heights = c(2,1), 
                          font.label = list(family = "Helvetica",
                                            color = "black", size = 8,
                                            face = "bold"))
fig4

######## RQ3: Does the proportion of students assigned to each profile vary across courses and disciplines? ########
#### summary statistics: emotion profile x course ####
#activated
instructordata[instructordata$profile_name == "activated_emoter",]$pct_profile |> mean()
instructordata[instructordata$profile_name == "activated_emoter",]$pct_profile |> plotrix::std.error()
instructordata[instructordata$profile_name == "activated_emoter",]$pct_profile |> range()

#positive
instructordata[instructordata$profile_name == "positive_emoter",]$pct_profile |> mean()
instructordata[instructordata$profile_name == "positive_emoter",]$pct_profile |> plotrix::std.error()
instructordata[instructordata$profile_name == "positive_emoter",]$pct_profile |> range()

#low
instructordata[instructordata$profile_name == "low_emoter",]$pct_profile |> mean()
instructordata[instructordata$profile_name == "low_emoter",]$pct_profile |> plotrix::std.error()
instructordata[instructordata$profile_name == "low_emoter",]$pct_profile |> range()

#negative
instructordata[instructordata$profile_name == "negative_emoter",]$pct_profile |> mean()
instructordata[instructordata$profile_name == "negative_emoter",]$pct_profile |> plotrix::std.error()
instructordata[instructordata$profile_name == "negative_emoter",]$pct_profile |> range()

#### Fisher's exact test: emotion profile x course ####
table(lcadata$pseudonym, lcadata$profile_name) |> 
  fisher.test(simulate.p.value = T)

#### summary statistics: emotion profile x discipline ####
table(lcadata$discipline_clean, lcadata$profile_name)

#### Chi-square test: emotion profile x discipline ####
table(lcadata$discipline_clean, lcadata$profile_name)

chisq.results <- table(lcadata$discipline_clean, lcadata$profile_name) |> chisq.test()
chisq.results$stdres
posthoc_tbl <- chisq.posthoc.test::chisq.posthoc.test(table(lcadata$discipline_clean, lcadata$profile_name),
                                                      method = "bonferroni")
posthoc_tbl

#### Fig: profile x course & discipline ####

fig5a <- instructordata |>
  mutate(profile_name = factor(profile_name, levels = c("negative_emoter", "low_emoter",
                                                        "positive_emoter", "activated_emoter"))) |>
  ggplot() +
  geom_bar(aes(y=forcats::fct_reorder(pseudonym, activated_pct),
               x=count, fill = profile_name), position="fill", stat="identity") +
  scale_fill_brewer(palette = "Dark2",
                    labels = c("Negative emoter", "Low emoter", "Positive emoter", "Activated emoter")) +
  scale_y_discrete(labels = rev(seq(1:52))) +
  guides(fill = guide_legend(reverse = T)) +
  labs(x="Proportion of students", y="Course ID", fill = "Profile") +
  theme_classic() +
  theme(text = element_text(family="Helvetica", color = "black", size = 8),
        legend.position = "bottom",
        legend.margin = margin(0,0,0,0))

fig5a

fig5b <- instructordata |>
  mutate(profile_name = factor(profile_name, levels = c("negative_emoter", "low_emoter",
                                                        "positive_emoter", "activated_emoter"))) |>
  ggplot(aes(x=pct_profile, y=profile_name)) +
  geom_jitter(color = "gray", height = 0.25) +
  stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.25) +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 3, color = "dodgerblue3") +
  labs(x = "Proportion of students", y = "Profile name") +
  scale_y_discrete(labels=c("activated_emoter" = "Activated emoter",
                            "negative_emoter" = "Negative emoter",
                            "positive_emoter" = "Positive emoter",
                            "low_emoter" = "Low emoter")) +
  theme_classic() +
  theme(text = element_text(family="Helvetica", color = "black", size = 8))

fig5b

instructordata$discipline_clean <- NA
instructordata[instructordata$discipline == "Biology" & !is.na(instructordata$discipline),]$discipline_clean <- "biology"
instructordata[instructordata$discipline == "Chemistry" & !is.na(instructordata$discipline),]$discipline_clean <- "chemistry"
instructordata[instructordata$discipline == "Physics" & !is.na(instructordata$discipline),]$discipline_clean <- "physics"
instructordata[instructordata$discipline != "Physics" & 
                 instructordata$discipline != "Chemistry" & 
                 instructordata$discipline != "Biology" & !is.na(instructordata$discipline),]$discipline_clean <- "other"

discipline_df <- matrix(NA, nrow = 16, ncol = 4) |> as.data.frame()
colnames(discipline_df) <- c("discipline", "profile_name", "mean_pct_prof", "se_pct_prof")
discipline_df$profile_name <- rep(c("negative_emoter", "low_emoter",
                                    "positive_emoter", "activated_emoter"),
                                  4)
discipline_df$discipline <- c(rep("biology", 4), rep("chemistry", 4), rep("physics", 4), rep("other", 4))

disciplines <- c("biology", "chemistry", "physics", "other")
profiles <- c("negative_emoter", "low_emoter",
              "positive_emoter", "activated_emoter")
for(i in disciplines){
  for(j in profiles){
    discipline_df[discipline_df$discipline == i & 
                    discipline_df$profile_name == j,]$mean_pct_prof <- mean(
                      instructordata[instructordata$discipline_clean == i & 
                                       instructordata$profile_name == j,]$pct_profile)
  }}

for(i in disciplines){
  for(j in profiles){
    discipline_df[discipline_df$discipline == i & 
                    discipline_df$profile_name == j,]$se_pct_prof <- plotrix::std.error(
                      instructordata[instructordata$discipline_clean == i & 
                                       instructordata$profile_name == j,]$pct_profile)
  }}


fig5c <- discipline_df |>
  mutate(profile_name = factor(profile_name, levels = c("activated_emoter","positive_emoter", 
                                                        "low_emoter","negative_emoter"
  ))) |>
  mutate(discipline = factor(discipline, levels = c("biology", "chemistry",
                                                    "physics", "other"))) |>
  ggplot(aes(x=discipline, fill = discipline)) +
  geom_col(aes(y=mean_pct_prof), position = "dodge", color = "black", linewidth = 0.25) +
  geom_errorbar(aes(ymin = mean_pct_prof-se_pct_prof, ymax = mean_pct_prof+se_pct_prof), position = "dodge",
                linewidth = 0.4, width = 0.3) +
  scale_y_continuous(expand = c(0,0), limits = c(0,0.6)) +
  labs(x = "", y = "Proportion of students", fill = "Discipline") +
  scale_fill_brewer(palette = "Accent",
                    labels = c("Biology", "Chemistry", "Physics", "Other")) +
  facet_wrap(.~profile_name, nrow = 1,labeller=as_labeller(c("activated_emoter" = "Activated emoter",
                                                             "negative_emoter" = "Negative emoter",
                                                             "positive_emoter" = "Positive emoter",
                                                             "low_emoter" = "Low emoter")),
             strip.position = "bottom") +
  theme_classic() +
  theme(text = element_text(family="Helvetica", color = "black", size = 8),
        axis.text.x = element_blank(),
        axis.title.x = element_blank(),
        axis.ticks.x = element_blank(),
        legend.position = "bottom",
        legend.margin = margin(0,0,0,0),
        strip.background = element_blank(),
        strip.text = element_text(size = 8),
        strip.placement = "outside")

fig5c

fig5_top <- ggpubr::ggarrange(fig5a, fig5b, ncol = 1, 
                              heights = c(2.5,1),
                              labels = c("a.", "b."), 
                              font.label = list(family = "Helvetica",
                                                color = "black", size = 8,
                                                face = "bold"))
fig5_top

fig5 <- ggpubr::ggarrange(fig5_top, fig5c, ncol = 1, 
                          heights = c(3,1),
                          labels = c("", "c."), 
                          font.label = list(family = "Helvetica",
                                            color = "black", size = 8,
                                            face = "bold"))
fig5

#### Fig: proportion of profiles by course disaggregated by discipline ----

s2_bio <- instructordata |>
  filter(discipline_clean == "biology") |>
  mutate(profile_name = factor(profile_name, levels = c("negative_emoter", "low_emoter",
                                                        "positive_emoter", "activated_emoter"))) |>
  ggplot() +
  geom_bar(aes(y=forcats::fct_reorder(pseudonym, activated_pct),
               x=count, fill = profile_name), position="fill", stat="identity") +
  scale_fill_brewer(palette = "Dark2",
                    labels = c("Negative emoter", "Low emoter", "Positive emoter", "Activated emoter")) +
  guides(fill = guide_legend(reverse = T)) +
  labs(x="", y="Course ID", fill = "Profile", title = "Biology") +
  theme_classic() +
  theme(text = element_text(family="Helvetica", color = "black", size = 8),
        title = element_text(family="Helvetica", color = "black", size = 8),
        axis.title.x = element_blank(),
        axis.text.y = element_blank(),
        legend.position = "none",
        legend.margin = margin(0,0,0,0))

s2_bio

s2_chem <- instructordata |>
  filter(discipline_clean == "chemistry") |>
  mutate(profile_name = factor(profile_name, levels = c("negative_emoter", "low_emoter",
                                                        "positive_emoter", "activated_emoter"))) |>
  ggplot() +
  geom_bar(aes(y=forcats::fct_reorder(pseudonym, activated_pct),
               x=count, fill = profile_name), position="fill", stat="identity") +
  scale_fill_brewer(palette = "Dark2",
                    labels = c("Negative emoter", "Low emoter", "Positive emoter", "Activated emoter")) +
  guides(fill = guide_legend(reverse = T)) +
  labs(x="", y="Course ID", fill = "Profile", title = "Chemistry") +
  theme_classic() +
  theme(text = element_text(family="Helvetica", color = "black", size = 8),
        title = element_text(family="Helvetica", color = "black", size = 8),
        axis.title.x = element_blank(),
        axis.text.y = element_blank(),
        legend.position = "none",
        legend.margin = margin(0,0,0,0))

s2_chem

s2_phys <- instructordata |>
  filter(discipline_clean == "physics") |>
  mutate(profile_name = factor(profile_name, levels = c("negative_emoter", "low_emoter",
                                                        "positive_emoter", "activated_emoter"))) |>
  ggplot() +
  geom_bar(aes(y=forcats::fct_reorder(pseudonym, activated_pct),
               x=count, fill = profile_name), position="fill", stat="identity") +
  scale_fill_brewer(palette = "Dark2",
                    labels = c("Negative emoter", "Low emoter", "Positive emoter", "Activated emoter")) +
  guides(fill = guide_legend(reverse = T)) +
  labs(x="", y="Course ID", fill = "Profile", title = "Physics") +
  theme_classic() +
  theme(text = element_text(family="Helvetica", color = "black", size = 8),
        title = element_text(family="Helvetica", color = "black", size = 8),
        axis.title.x = element_blank(),
        axis.text.y = element_blank(),
        legend.position = "none",
        legend.margin = margin(0,0,0,0))

s2_phys

s2_other <- instructordata |>
  filter(discipline_clean == "other") |>
  mutate(profile_name = factor(profile_name, levels = c("negative_emoter", "low_emoter",
                                                        "positive_emoter", "activated_emoter"))) |>
  ggplot() +
  geom_bar(aes(y=forcats::fct_reorder(pseudonym, activated_pct),
               x=count, fill = profile_name), position="fill", stat="identity") +
  scale_fill_brewer(palette = "Dark2",
                    labels = c("Negative emoter", "Low emoter", "Positive emoter", "Activated emoter")) +
  guides(fill = guide_legend(reverse = T)) +
  labs(x="Proportion of students", y="Course ID", fill = "Profile", title = "Other") +
  theme_classic() +
  theme(text = element_text(family="Helvetica", color = "black", size = 8),
        title = element_text(family="Helvetica", color = "black", size = 8),
        axis.text.y = element_blank(),
        legend.position = "bottom",
        legend.margin = margin(0,0,0,0))

s2_other

s2_top <- ggpubr::ggarrange(s2_bio, s2_chem, ncol = 1, heights = c(2,1))
s2_top

s2_bottom <- ggpubr::ggarrange(s2_phys, s2_other, ncol = 1, heights = c(1,1.4))
s2_bottom

figs2 <- ggpubr::ggarrange(s2_top, s2_bottom, ncol = 1, heights = c(1.8,1))
figs2


#### Saving figures ####
ggsave(filename = "~/Desktop/figs1_22may26.pdf", figs1, device = "pdf", units = "cm", width = 15, height = 8)
ggsave(filename = "~/Desktop/fig2_25may26.pdf", fig2, device = "pdf", units = "cm", width = 17, height = 8.5)
ggsave(filename = "~/Desktop/fig3_22jun26.pdf", fig3, device = "pdf", units = "cm", width = 17, height = 12)
ggsave(filename = "~/Desktop/fig4_27may26.pdf", fig4, device = "pdf", units = "cm", width = 8.5, height = 13)
ggsave(filename = "~/Desktop/fig5_27may26.pdf", fig5, device = "pdf", units = "cm", width = 17, height = 22.5)
ggsave(filename = "~/Desktop/figs2_27may26.pdf", figs2, device = "pdf", units = "cm", width = 17, height = 22.5)


