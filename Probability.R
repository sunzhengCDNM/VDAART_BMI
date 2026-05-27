library(ggplot2)
library(tidyverse)
library(childsds)
library(plyr)

bb <- read.table("all_metadata_0610.txt",header=T,row.names = 1,sep="\t")

bb_df <- bb %>%
  #    filter(Age >= 2) %>%
  #    filter(If_2_16S >= 1) %>%
  #    filter(cgender == "Female") %>%
  mutate(bmiz = sds(BMI,
                    age = Age,
                    sex = cgender, male = "Male", female =  "Female",
                    ref = cdc.ref,
                    item = "bmi",
                    type = "SDS"),
         bmipct = round(pnorm(bmiz)*100,2)) %>% 
  glimpse() 

bb_df_backup <- bb_df

bb_df <- bb_df_backup[bb_df_backup$cgender == "Female" & !is.na(bb_df_backup$cgender), ] #* 28.23 * 40.01|0.04%
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Female_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$cgender == "Female" & !is.na(bb_df_backup$cgender), ] #* 28.23 * 40.01|0.04%
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Female_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$cgender == "Female" & !is.na(bb_df_backup$cgender), ] #* 28.23 * 40.01|0.04%
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Female_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$cgender == "Female" & !is.na(bb_df_backup$cgender), ] #* 28.23 * 40.01|0.04%
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Female_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$cgender == "Male" & !is.na(bb_df_backup$cgender), ] #NA 4.67 NA 25.45|1.29%
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Male_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$cgender == "Male" & !is.na(bb_df_backup$cgender), ] #NA 4.67 NA 25.45|1.29%
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Male_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$cgender == "Male" & !is.na(bb_df_backup$cgender), ] #NA 4.67 NA 25.45|1.29%
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Male_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$cgender == "Male" & !is.na(bb_df_backup$cgender), ] #NA 4.67 NA 25.45|1.29%
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Male_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$ppbmi_c == "N" & !is.na(bb_df_backup$ppbmi_c), ] #* 34.64 NA 31.56
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/ppbmi_c_N_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$ppbmi_c == "N" & !is.na(bb_df_backup$ppbmi_c), ] #* 34.64 NA 31.56
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/ppbmi_c_N_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$ppbmi_c == "N" & !is.na(bb_df_backup$ppbmi_c), ] #* 34.64 NA 31.56
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/ppbmi_c_N_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$ppbmi_c == "N" & !is.na(bb_df_backup$ppbmi_c), ] #* 34.64 NA 31.56
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/ppbmi_c_N_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$ppbmi_c == "O" & !is.na(bb_df_backup$ppbmi_c), ] #NA -6.96 NA -0.50
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/ppbmi_c_O_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$ppbmi_c == "O" & !is.na(bb_df_backup$ppbmi_c), ] #NA -6.96 NA -0.50
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/ppbmi_c_O_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$ppbmi_c == "O" & !is.na(bb_df_backup$ppbmi_c), ] #NA -6.96 NA -0.50
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/ppbmi_c_O_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$ppbmi_c == "O" & !is.na(bb_df_backup$ppbmi_c), ] #NA -6.96 NA -0.50
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/ppbmi_c_O_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$site == "A" & !is.na(bb_df_backup$site), ] #SD #* 48.59 * 64.39
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/site_SD_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$site == "A" & !is.na(bb_df_backup$site), ] #SD #* 48.59 * 64.39
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/site_SD_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$site == "A" & !is.na(bb_df_backup$site), ] #SD #* 48.59 * 64.39
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/site_SD_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$site == "A" & !is.na(bb_df_backup$site), ] #SD #* 48.59 * 64.39
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/site_SD_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$site == "B" & !is.na(bb_df_backup$site), ] #BOS #NA 2.41 NA 26.74
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/site_BOS_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$site == "B" & !is.na(bb_df_backup$site), ] #BOS #NA 2.41 NA 26.74
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/site_BOS_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$site == "B" & !is.na(bb_df_backup$site), ] #BOS #NA 2.41 NA 26.74
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/site_BOS_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$site == "B" & !is.na(bb_df_backup$site), ] #BOS #NA 2.41 NA 26.74
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/site_BOS_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$site == "C" & !is.na(bb_df_backup$site), ] #SL #NA 1.38 NA 
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/site_SL_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$site == "C" & !is.na(bb_df_backup$site), ] #SL #NA 1.38 NA 
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/site_SL_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$site == "C" & !is.na(bb_df_backup$site), ] #SL #NA 1.38 NA 
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/site_SL_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$site == "C" & !is.na(bb_df_backup$site), ] #SL #NA 1.38 NA 
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/site_SL_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$educ == "College_graduate_or_Graduate_school" & !is.na(bb_df_backup$educ), ] #NA 26.65 NA 37.39
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/College_graduate_or_Graduate_school_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$educ == "College_graduate_or_Graduate_school" & !is.na(bb_df_backup$educ), ] #NA 26.65 NA 37.39
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/College_graduate_or_Graduate_school_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$educ == "College_graduate_or_Graduate_school" & !is.na(bb_df_backup$educ), ] #NA 26.65 NA 37.39
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/College_graduate_or_Graduate_school_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$educ == "College_graduate_or_Graduate_school" & !is.na(bb_df_backup$educ), ] #NA 26.65 NA 37.39
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/College_graduate_or_Graduate_school_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$educ == "Some_college" & !is.na(bb_df_backup$educ), ] #NA -14.18 NA -18.40
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Some_college_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$educ == "Some_college" & !is.na(bb_df_backup$educ), ] #NA -14.18 NA -18.40
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Some_college_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$educ == "Some_college" & !is.na(bb_df_backup$educ), ] #NA -14.18 NA -18.40
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Some_college_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$educ == "Some_college" & !is.na(bb_df_backup$educ), ] #NA -14.18 NA -18.40
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Some_college_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$educ == "High_school_Technical_school" & !is.na(bb_df_backup$educ), ] #NA 22.47 NA 44.71
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/High_school_Technical_school_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$educ == "High_school_Technical_school" & !is.na(bb_df_backup$educ), ] #NA 22.47 NA 44.71
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/High_school_Technical_school_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$educ == "High_school_Technical_school" & !is.na(bb_df_backup$educ), ] #NA 22.47 NA 44.71
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/High_school_Technical_school_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$educ == "High_school_Technical_school" & !is.na(bb_df_backup$educ), ] #NA 22.47 NA 44.71
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/High_school_Technical_school_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$educ == "Less_than_high_school" & !is.na(bb_df_backup$educ), ] #NA 18.12 NA 69.84
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Less_than_high_school_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$educ == "Less_than_high_school" & !is.na(bb_df_backup$educ), ] #NA 18.12 NA 69.84
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Less_than_high_school_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$educ == "Less_than_high_school" & !is.na(bb_df_backup$educ), ] #NA 18.12 NA 69.84
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Less_than_high_school_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$educ == "Less_than_high_school" & !is.na(bb_df_backup$educ), ] #NA 18.12 NA 69.84
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Less_than_high_school_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$mincome %in% "low" & !is.na(bb_df_backup$mincome), ] #NA -5.41 NA 3.82
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/income_low_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$mincome %in% "low" & !is.na(bb_df_backup$mincome), ] #NA -5.41 NA 3.82
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/income_low_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$mincome %in% "low" & !is.na(bb_df_backup$mincome), ] #NA -5.41 NA 3.82
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/income_low_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$mincome %in% "low" & !is.na(bb_df_backup$mincome), ] #NA -5.41 NA 3.82
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/income_low_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$mincome %in% "mid" & !is.na(bb_df_backup$mincome), ] #NA 25.51 * 54.39
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/income_mid_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$mincome %in% "mid" & !is.na(bb_df_backup$mincome), ] #NA 25.51 * 54.39
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/income_mid_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$mincome %in% "mid" & !is.na(bb_df_backup$mincome), ] #NA 25.51 * 54.39
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/income_mid_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$mincome %in% "mid" & !is.na(bb_df_backup$mincome), ] #NA 25.51 * 54.39
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/income_mid_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$mincome %in% "high" & !is.na(bb_df_backup$mincome), ] #* 77.49 * 89.43
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/income_high_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$mincome %in% "high" & !is.na(bb_df_backup$mincome), ] #* 77.49 * 89.43
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/income_high_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$mincome %in% "high" & !is.na(bb_df_backup$mincome), ] #* 77.49 * 89.43
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/income_high_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$mincome %in% "high" & !is.na(bb_df_backup$mincome), ] #* 77.49 * 89.43
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/income_high_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$mstat == "Married" & !is.na(bb_df_backup$mstat), ] #* 35.01 * 49.69
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Married_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$mstat == "Married" & !is.na(bb_df_backup$mstat), ] #* 35.01 * 49.69
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Married_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$mstat == "Married" & !is.na(bb_df_backup$mstat), ] #* 35.01 * 49.69
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Married_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$mstat == "Married" & !is.na(bb_df_backup$mstat), ] #* 35.01 * 49.69
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Married_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$mstat == "Not_married" & !is.na(bb_df_backup$mstat), ] #NA 0.90 NA 18.37
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Not_married_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$mstat == "Not_married" & !is.na(bb_df_backup$mstat), ] #NA 0.90 NA 18.37
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Not_married_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$mstat == "Not_married" & !is.na(bb_df_backup$mstat), ] #NA 0.90 NA 18.37
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Not_married_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$mstat == "Not_married" & !is.na(bb_df_backup$mstat), ] #NA 0.90 NA 18.37
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Not_married_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$methnicity == "Not_Hispanic_or_Latino" & !is.na(bb_df_backup$methnicity), ] #NA 16.02 NA 30.77
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Not_Hispanic_or_Latino_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$methnicity == "Not_Hispanic_or_Latino" & !is.na(bb_df_backup$methnicity), ] #NA 16.02 NA 30.77
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Not_Hispanic_or_Latino_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$methnicity == "Not_Hispanic_or_Latino" & !is.na(bb_df_backup$methnicity), ] #NA 16.02 NA 30.77
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Not_Hispanic_or_Latino_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$methnicity == "Not_Hispanic_or_Latino" & !is.na(bb_df_backup$methnicity), ] #NA 16.02 NA 30.77
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Not_Hispanic_or_Latino_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$methnicity == "Hispanic_or_Latino" & !is.na(bb_df_backup$methnicity), ] #NA 21.23 NA 41.08
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Hispanic_or_Latino_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$methnicity == "Hispanic_or_Latino" & !is.na(bb_df_backup$methnicity), ] #NA 21.23 NA 41.08
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Hispanic_or_Latino_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$methnicity == "Hispanic_or_Latino" & !is.na(bb_df_backup$methnicity), ] #NA 21.23 NA 41.08
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Hispanic_or_Latino_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$methnicity == "Hispanic_or_Latino" & !is.na(bb_df_backup$methnicity), ] #NA 21.23 NA 41.08
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Hispanic_or_Latino_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$mrace == "Black_or_African_American" & !is.na(bb_df_backup$mrace), ] #NA -6.68 NA 13.67
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Black_or_African_American_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$mrace == "Black_or_African_American" & !is.na(bb_df_backup$mrace), ] #NA -6.68 NA 13.67
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Black_or_African_American_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$mrace == "Black_or_African_American" & !is.na(bb_df_backup$mrace), ] #NA -6.68 NA 13.67
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Black_or_African_American_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$mrace == "Black_or_African_American" & !is.na(bb_df_backup$mrace), ] #NA -6.68 NA 13.67
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Black_or_African_American_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$mrace == "White" & !is.na(bb_df_backup$mrace), ] #NA 27.39 NA 34.91
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/White_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$mrace == "White" & !is.na(bb_df_backup$mrace), ] #NA 27.39 NA 34.91
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/White_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$mrace == "White" & !is.na(bb_df_backup$mrace), ] #NA 27.39 NA 34.91
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/White_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$mrace == "White" & !is.na(bb_df_backup$mrace), ] #NA 27.39 NA 34.91
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/White_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$mrace == "Other" & !is.na(bb_df_backup$mrace), ] #* 59.21 * 74.73
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Other_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$mrace == "Other" & !is.na(bb_df_backup$mrace), ] #* 59.21 * 74.73
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Other_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$mrace == "Other" & !is.na(bb_df_backup$mrace), ] #* 59.21 * 74.73
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Other_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$mrace == "Other" & !is.na(bb_df_backup$mrace), ] #* 59.21 * 74.73
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Other_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$masthma == "Yes" & !is.na(bb_df_backup$masthma), ] #* 36.99 * 52.79
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/masthmaY_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$masthma == "Yes" & !is.na(bb_df_backup$masthma), ] #* 36.99 * 52.79
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/masthmaY_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$masthma == "Yes" & !is.na(bb_df_backup$masthma), ] #* 36.99 * 52.79
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/masthmaY_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$masthma == "Yes" & !is.na(bb_df_backup$masthma), ] #* 36.99 * 52.79
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/masthmaY_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$masthma == "No" & !is.na(bb_df_backup$masthma), ] #NA 4.29 NA 17.80
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/masthmaN_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$masthma == "No" & !is.na(bb_df_backup$masthma), ] #NA 4.29 NA 17.80
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/masthmaN_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$masthma == "No" & !is.na(bb_df_backup$masthma), ] #NA 4.29 NA 17.80
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/masthmaN_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$masthma == "No" & !is.na(bb_df_backup$masthma), ] #NA 4.29 NA 17.80
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/masthmaN_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$trmt == "A" & !is.na(bb_df_backup$trmt), ] #NA 21.09 * 47.56
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/trmtA_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$trmt == "A" & !is.na(bb_df_backup$trmt), ] #NA 21.09 * 47.56
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/trmtA_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$trmt == "A" & !is.na(bb_df_backup$trmt), ] #NA 21.09 * 47.56
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/trmtA_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$trmt == "A" & !is.na(bb_df_backup$trmt), ] #NA 21.09 * 47.56
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/trmtA_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$trmt == "B" & !is.na(bb_df_backup$trmt), ] #NA 12.14 NA 14.80 
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/trmtB_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$trmt == "B" & !is.na(bb_df_backup$trmt), ] #NA 12.14 NA 14.80 
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/trmtB_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$trmt == "B" & !is.na(bb_df_backup$trmt), ] #NA 12.14 NA 14.80 
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/trmtB_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$trmt == "B" & !is.na(bb_df_backup$trmt), ] #NA 12.14 NA 14.80 
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/trmtB_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$breastfedfirstyr == "Yes" & !is.na(bb_df_backup$breastfedfirstyr), ] #* 33.55 * 44.38
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/breastfedfirstyrY_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$breastfedfirstyr == "Yes" & !is.na(bb_df_backup$breastfedfirstyr), ] #* 33.55 * 44.38
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/breastfedfirstyrY_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$breastfedfirstyr == "Yes" & !is.na(bb_df_backup$breastfedfirstyr), ] #* 33.55 * 44.38
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/breastfedfirstyrY_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$breastfedfirstyr == "Yes" & !is.na(bb_df_backup$breastfedfirstyr), ] #* 33.55 * 44.38
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/breastfedfirstyrY_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$breastfedfirstyr == "No" & !is.na(bb_df_backup$breastfedfirstyr), ] #NA -2.87 NA 15.04
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/breastfedfirstyrN_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$breastfedfirstyr == "No" & !is.na(bb_df_backup$breastfedfirstyr), ] #NA -2.87 NA 15.04
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/breastfedfirstyrN_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$breastfedfirstyr == "No" & !is.na(bb_df_backup$breastfedfirstyr), ] #NA -2.87 NA 15.04
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/breastfedfirstyrN_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$breastfedfirstyr == "No" & !is.na(bb_df_backup$breastfedfirstyr), ] #NA -2.87 NA 15.04
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/breastfedfirstyrN_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$cethnicity == "Not_Hispanic_or_Latino" & !is.na(bb_df_backup$cethnicity), ] #NA 15.27 NA 31.39
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Not_Hispanic_or_Latino_C_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$cethnicity == "Not_Hispanic_or_Latino" & !is.na(bb_df_backup$cethnicity), ] #NA 15.27 NA 31.39
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Not_Hispanic_or_Latino_C_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$cethnicity == "Not_Hispanic_or_Latino" & !is.na(bb_df_backup$cethnicity), ] #NA 15.27 NA 31.39
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Not_Hispanic_or_Latino_C_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$cethnicity == "Not_Hispanic_or_Latino" & !is.na(bb_df_backup$cethnicity), ] #NA 15.27 NA 31.39
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Not_Hispanic_or_Latino_C_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$cethnicity == "Hispanic_or_Latino" & !is.na(bb_df_backup$cethnicity), ] #NA 25.69 NA 39.55
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Hispanic_or_Latino_C_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$cethnicity == "Hispanic_or_Latino" & !is.na(bb_df_backup$cethnicity), ] #NA 25.69 NA 39.55
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Hispanic_or_Latino_C_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$cethnicity == "Hispanic_or_Latino" & !is.na(bb_df_backup$cethnicity), ] #NA 25.69 NA 39.55
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Hispanic_or_Latino_C_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$cethnicity == "Hispanic_or_Latino" & !is.na(bb_df_backup$cethnicity), ] #NA 25.69 NA 39.55
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Hispanic_or_Latino_C_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$crace == "Black_African_American" & !is.na(bb_df_backup$crace), ] #NA -0.88 NA 23.47
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Black_African_American_C_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$crace == "Black_African_American" & !is.na(bb_df_backup$crace), ] #NA -0.88 NA 23.47
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Black_African_American_C_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$crace == "Black_African_American" & !is.na(bb_df_backup$crace), ] #NA -0.88 NA 23.47
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Black_African_American_C_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$crace == "Black_African_American" & !is.na(bb_df_backup$crace), ] #NA -0.88 NA 23.47
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Black_African_American_C_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$crace == "White" & !is.na(bb_df_backup$crace), ] #*NA 27.26 NA 32.93
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/White_C_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$crace == "White" & !is.na(bb_df_backup$crace), ] #*NA 27.26 NA 32.93
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/White_C_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$crace == "White" & !is.na(bb_df_backup$crace), ] #*NA 27.26 NA 32.93
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/White_C_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$crace == "White" & !is.na(bb_df_backup$crace), ] #*NA 27.26 NA 32.93
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/White_C_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$crace == "Other" & !is.na(bb_df_backup$crace), ] #* 48.21 NA 50.46
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Other_C_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$crace == "Other" & !is.na(bb_df_backup$crace), ] #* 48.21 NA 50.46
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Other_C_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$crace == "Other" & !is.na(bb_df_backup$crace), ] #* 48.21 NA 50.46
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Other_C_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$crace == "Other" & !is.na(bb_df_backup$crace), ] #* 48.21 NA 50.46
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Other_C_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$formulafirstyr == "Yes" & !is.na(bb_df_backup$formulafirstyr), ] #NA 13.82 * 28.23
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/formulafirstyrY_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$formulafirstyr == "Yes" & !is.na(bb_df_backup$formulafirstyr), ] #NA 13.82 * 28.23
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/formulafirstyrY_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$formulafirstyr == "Yes" & !is.na(bb_df_backup$formulafirstyr), ] #NA 13.82 * 28.23
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/formulafirstyrY_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$formulafirstyr == "Yes" & !is.na(bb_df_backup$formulafirstyr), ] #NA 13.82 * 28.23
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/formulafirstyrY_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$formulafirstyr == "No" & !is.na(bb_df_backup$formulafirstyr), ] #NA 16.36 NA 25.87
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/formulafirstyrN_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$formulafirstyr == "No" & !is.na(bb_df_backup$formulafirstyr), ] #NA 16.36 NA 25.87
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/formulafirstyrN_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$formulafirstyr == "No" & !is.na(bb_df_backup$formulafirstyr), ] #NA 16.36 NA 25.87
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/formulafirstyrN_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$formulafirstyr == "No" & !is.na(bb_df_backup$formulafirstyr), ] #NA 16.36 NA 25.87
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/formulafirstyrN_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$yr3asthma == "TRUE" & !is.na(bb_df_backup$yr3asthma), ] #NA 19.12 NA 38.11
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/yr3asthma_Y_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$yr3asthma == "TRUE" & !is.na(bb_df_backup$yr3asthma), ] #NA 19.12 NA 38.11
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/yr3asthma_Y_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$yr3asthma == "TRUE" & !is.na(bb_df_backup$yr3asthma), ] #NA 19.12 NA 38.11
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/yr3asthma_Y_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$yr3asthma == "TRUE" & !is.na(bb_df_backup$yr3asthma), ] #NA 19.12 NA 38.11
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/yr3asthma_Y_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$yr3asthma == "FALSE" & !is.na(bb_df_backup$yr3asthma), ] #NA 16.24 * 30.92
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/yr3asthma_N_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$yr3asthma == "FALSE" & !is.na(bb_df_backup$yr3asthma), ] #NA 16.24 * 30.92
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/yr3asthma_N_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$yr3asthma == "FALSE" & !is.na(bb_df_backup$yr3asthma), ] #NA 16.24 * 30.92
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/yr3asthma_N_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$yr3asthma == "FALSE" & !is.na(bb_df_backup$yr3asthma), ] #NA 16.24 * 30.92
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/yr3asthma_N_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$gestageweeks_b == "Term" & !is.na(bb_df_backup$gestageweeks_b), ] #* 22.94 * 32.50
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Term_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$gestageweeks_b == "Term" & !is.na(bb_df_backup$gestageweeks_b), ] #* 22.94 * 32.50
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Term_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$gestageweeks_b == "Term" & !is.na(bb_df_backup$gestageweeks_b), ] #* 22.94 * 32.50
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Term_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$gestageweeks_b == "Term" & !is.na(bb_df_backup$gestageweeks_b), ] #* 22.94 * 32.50
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/Term_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$gestageweeks_b == "PreTerm" & !is.na(bb_df_backup$gestageweeks_b), ] #NA -9.08 NA 21.73
#=====repeat for every factors====No1.modedelivery_simp_Vaginal/C-section
mean_df_index <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$modedelivery_simp == "C_section"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + modedelivery_simp, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "C_section"]
  vaginal_mean <- mean_df$bmipct[mean_df$modedelivery_simp == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.06) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/PreTerm_1.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$gestageweeks_b == "PreTerm" & !is.na(bb_df_backup$gestageweeks_b), ] #NA -9.08 NA 21.73
#=====repeat for every factors====No2.emergency_CS_yes/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/PreTerm_2.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$gestageweeks_b == "PreTerm" & !is.na(bb_df_backup$gestageweeks_b), ] #NA -9.08 NA 21.73
#=====repeat for every factors====No3.emergency_CS_no/Vaginal
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Vaginal"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "Vaginal"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/PreTerm_3.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

bb_df <- bb_df_backup[bb_df_backup$gestageweeks_b == "PreTerm" & !is.na(bb_df_backup$gestageweeks_b), ] #NA -9.08 NA 21.73
#=====repeat for every factors====No4.emergency_CS_yes/no
mean_df_index <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
vaginal_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "No"]
c_section_mean_index <- mean_df_index$bmipct[mean_df_index$emergency_CS == "Yes"]
mean_difference_sum_index <- sum(c_section_mean_index - vaginal_mean_index)
mean_difference_sum_index
#====shuffle 1000 times====
mean_difference_sums <- numeric(10000)
for (i in 1:10000) {
  bb_df <- ddply(bb_df, "Stage", transform, bmipct = sample(bmipct)) # shuffle within Stage
  mean_df <- aggregate(bmipct ~ Stage + emergency_CS, data = bb_df, FUN = mean)
  c_section_mean <- mean_df$bmipct[mean_df$emergency_CS == "Yes"]
  vaginal_mean <- mean_df$bmipct[mean_df$emergency_CS == "No"]
  mean_difference_sums[i] <- sum(c_section_mean - vaginal_mean)
}
#====density plot#====
ggplot(data.frame(mean_difference_sums), aes(x=mean_difference_sums)) + geom_density(fill="skyblue", color = NA, alpha = 0.5) + labs(x = "Sum of Mean Difference", y = "Density") +  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  xlim(-100, 100) +  ylim(0,0.05) +
  geom_vline(xintercept = sort(mean_difference_sums)[10], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = sort(mean_difference_sums)[9990], linetype = "dashed", color = "grey", linewidth = 0.5) +
  geom_vline(xintercept = mean_difference_sum_index, linetype = "dashed", linewidth = 0.5) +
  annotate("text", x = mean_difference_sum_index, y = 0.01, label = paste(sum(mean_difference_sums >= mean_difference_sum_index)/100,"%"), hjust = -0.2, vjust = -1)
ggsave("Probability/PreTerm_4.pdf", plot = last_plot(),width =4,height = 3, dpi = 300) #*** 
#=====repeat over====

