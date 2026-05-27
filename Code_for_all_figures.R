#please set up the working folder e.g, setwd("/Users/spzsu/Library/CloudStorage/OneDrive-Personal/VDAART/VDAART_BMI/Paper/Channing review")
setwd("./")

#make sure you have installed the belowing packages
library(ggplot2)
library(tidyverse)
library(childsds)
library(plyr)
library(ggsignif)
library(lme4)
library(lmerTest)
library(viridis)
library(dplyr)
library(pheatmap)
library(randomForest)
library(caret)
library(pROC)

#data pre-treatment
bb <- read.table("all_metadata_0610.txt",header=T,row.names = 1,sep="\t")

bb_df <- bb %>%
  mutate(bmiz = sds(BMI,
                    age = Age,
                    sex = cgender, male = "Male", female =  "Female",
                    ref = cdc.ref,
                    item = "bmi",
                    type = "SDS"),
         bmipct = round(pnorm(bmiz)*100,2)) %>% 
  glimpse() 

#====Figure 1a====
# t-test for every stage
results <- lapply(unique(bb_df$Stage), function(s) {
  data_stage <- subset(bb_df, Stage == s)
  t.test(bmipct ~ modedelivery_simp, data=data_stage)
})
# p-values calculation and extraction
significance <- sapply(results, function(x) x$p.value)
names(significance) <- unique(bb_df$Stage)
significance_levels <- ifelse(significance < 0.05, "*", "ns") 

ggplot(bb_df, aes(x=Stage, y=bmipct, group=modedelivery_simp, fill=modedelivery_simp)) +
  geom_smooth(aes(color=modedelivery_simp), size=1, se=FALSE, method="loess") +
  geom_text(data=data.frame(Stage=names(significance_levels), y=95, label=significance_levels), 
            aes(x=Stage, y=y, label=label), inherit.aes=FALSE, vjust=-0.5) +
  theme_bw() +
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank()) +
  scale_y_continuous(limits = c(0, 100))

ggsave("All_BMI_simCD.pdf",plot=last_plot(),width = 4, height = 5, dpi = 300)

#====Figure 1b====
plot_data <- bb_df %>%
  filter(!is.na(bmipct),  
         Stage %in% c("2Y","3Y","4Y","5Y","6Y","7Y","8Y")) %>%  
  mutate(Stage = factor(Stage, levels = c("2Y","3Y","4Y","5Y","6Y","7Y","8Y")))  

# density
ggplot(plot_data, aes(x = BMI, color = modedelivery_simp)) +
  geom_density(linewidth = 0.8, alpha = 0.7) +
  facet_wrap(~ Stage, nrow = 1) +  
  labs(x = "BMI",
       y = "Density",
       color = "Birth mode") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "right",
        strip.background = element_rect(fill = "grey90"),
        panel.spacing = unit(1, "lines")) +
  scale_color_brewer(palette = "Set1") 
ggsave("Density_polt_bmipct_modedelivery_simp.pdf",plot=last_plot(),width = 18, height = 3, dpi = 300)

#====Figure 1c====
# ANOVA for every stage
results <- lapply(unique(bb_df$Stage), function(s) {
  data_stage <- subset(bb_df, Stage == s)
  aov_result <- aov(bmipct ~ emergency_CS, data=data_stage)
  summary_aov <- summary(aov_result)
  p_value <- summary_aov[[1]]$'Pr(>F)'[1]  
  p_value 
})
# P values extraction
significance <- sapply(results, as.numeric) 
names(significance) <- unique(bb_df$Stage)
# significant
significance_levels <- ifelse(significance < 0.05, "*", "ns")

p <- ggplot(bb_df, aes(x=Stage, y=bmipct, group=emergency_CS, fill=emergency_CS)) +
  geom_smooth(aes(color=emergency_CS), size=1, se=FALSE, method="loess") +
  theme_bw() +  scale_y_continuous(limits = c(0, 100))
# marker for significance
p <- p + geom_text(data=data.frame(Stage=names(significance_levels), y=95, label=significance_levels), 
                   aes(x=Stage, y=y, label=label), inherit.aes=FALSE, vjust=-0.5)
p <- p + scale_fill_manual(values=c("Yes"="red", "Vaginal"="blue")) +
  scale_color_manual(values=c("Yes"="red", "Vaginal"="blue"))
print(p) 

ggsave("All_BMI_emCD.pdf",plot=last_plot(),width = 4, height = 5, dpi = 300)

#====Figure 1d====
ggplot(plot_data, aes(x = BMI, color = emergency_CS)) +
  geom_density(linewidth = 0.8, alpha = 0.7) +
  facet_wrap(~ Stage, nrow = 1) +  
  labs(x = "BMI",
       y = "Density",
       color = "Birth mode") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "right",
        strip.background = element_rect(fill = "grey90"),
        panel.spacing = unit(1, "lines")) +
  scale_color_brewer(palette = "Set1") 
ggsave("Density_polt_bmipct_modedelivery_emergencyCS.pdf",plot=last_plot(),width = 18, height = 3, dpi = 300)

#====Figure 2a-k====
#==sex emergency ***
ggplot(bb_df,aes(x=as.character(Stage),y=bmipct,group=emergency_CS,fill=emergency_CS))+geom_smooth(aes(color=emergency_CS), size=1,se=FALSE,method="loess")+theme_bw()+scale_y_continuous(limits = c(0, 100))+facet_grid(~cgender, scales = "free")+theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank())
ggsave("gender_emCD.pdf",plot=last_plot(),width = 6, height = 3, dpi = 300)
#==cethnicity emergency***
ggplot(bb_df,aes(x=as.character(Stage),y=bmipct,group=emergency_CS,fill=emergency_CS))+geom_smooth(aes(color=emergency_CS), size=1,se=FALSE,method="loess")+theme_bw()+scale_y_continuous(limits = c(0, 100))+facet_grid(~cethnicity, scales = "free")+theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank())
ggsave("cethnicity_emCD.pdf",plot=last_plot(),width = 6, height = 3, dpi = 300)
#==recirument site emergency***
ggplot(bb_df,aes(x=as.character(Stage),y=bmipct,group=emergency_CS,fill=emergency_CS))+geom_smooth(aes(color=emergency_CS), size=1,se=FALSE,method="loess")+theme_bw()+scale_y_continuous(limits = c(0, 100))+facet_grid(~site, scales = "free")+theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank())
ggsave("site_emCD.pdf",plot=last_plot(),width = 9, height = 3, dpi = 300)
#==gestageweeks_b  emergency***
ggplot(bb_df,aes(x=as.character(Stage),y=bmipct,group=emergency_CS,fill=emergency_CS))+geom_smooth(aes(color=emergency_CS), size=1,se=FALSE,method="loess")+theme_bw()+scale_y_continuous(limits = c(0, 100))+facet_grid(~gestageweeks_b, scales = "free")+theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank())
ggsave("gestageweeks_emCD.pdf",plot=last_plot(),width = 6, height = 3, dpi = 300)
#==marital emergency***
ggplot(bb_df,aes(x=as.character(Stage),y=bmipct,group=emergency_CS,fill=emergency_CS))+geom_smooth(aes(color=emergency_CS), size=1,se=FALSE,method="loess")+theme_bw()+scale_y_continuous(limits = c(0, 100))+facet_grid(~mstat, scales = "free")+theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank())
ggsave("mstat_emCD.pdf",plot=last_plot(),width = 9, height = 3, dpi = 300)
#==mincome emergency ***
ggplot(bb_df,aes(x=as.character(Stage),y=bmipct,group=emergency_CS,fill=emergency_CS))+geom_smooth(aes(color=emergency_CS), size=1,se=FALSE,method="loess")+theme_bw()+scale_y_continuous(limits = c(0, 100))+facet_grid(~mincome, scales = "free")+theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank())
ggsave("mincome__emCD.pdf",plot=last_plot(),width = 12, height = 3, dpi = 300)
#==masthma emergency ***
ggplot(bb_df,aes(x=as.character(Stage),y=bmipct,group=emergency_CS,fill=emergency_CS))+geom_smooth(aes(color=emergency_CS), size=1,se=FALSE,method="loess")+theme_bw()+scale_y_continuous(limits = c(0, 100))+facet_grid(~masthma, scales = "free")+theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank())
ggsave("masthma__emCD.pdf",plot=last_plot(),width = 6, height = 3, dpi = 300)
#==breastfedfirstyr emergency ***
ggplot(bb_df,aes(x=as.character(Stage),y=bmipct,group=emergency_CS,fill=emergency_CS))+geom_smooth(aes(color=emergency_CS), size=1,se=FALSE,method="loess")+theme_bw()+scale_y_continuous(limits = c(0, 100))+facet_grid(~breastfedfirstyr, scales = "free")+theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank())
ggsave("breastfedfirstyr__emCD.pdf",plot=last_plot(),width = 6, height = 3, dpi = 300)
#==formulafirstyr emergency ***
ggplot(bb_df,aes(x=as.character(Stage),y=bmipct,group=emergency_CS,fill=emergency_CS))+geom_smooth(aes(color=emergency_CS), size=1,se=FALSE,method="loess")+theme_bw()+scale_y_continuous(limits = c(0, 100))+facet_grid(~formulafirstyr, scales = "free")+theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank())
ggsave("formulafirstyr__emCD.pdf",plot=last_plot(),width = 6, height = 3, dpi = 300)
#==mrace emergency ***
ggplot(bb_df,aes(x=as.character(Stage),y=bmipct,group=emergency_CS,fill=emergency_CS))+geom_smooth(aes(color=emergency_CS), size=1,se=FALSE,method="loess")+theme_bw()+scale_y_continuous(limits = c(0, 100))+facet_grid(~mrace, scales = "free")+theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank())
ggsave("mrace__emCD.pdf",plot=last_plot(),width = 9, height = 3, dpi = 300)
#==birthweight emergency ***
ggplot(bb_df,aes(x=as.character(Stage),y=bmipct,group=emergency_CS,fill=emergency_CS))+geom_smooth(aes(color=emergency_CS), size=1,se=FALSE,method="loess")+theme_bw()+scale_y_continuous(limits = c(0, 100))+facet_grid(~Birthweight_3class, scales = "free")+theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank())
ggsave("birthweight_emCD.pdf",plot=last_plot(),width = 8, height = 3, dpi = 300)

#==Fig. S1 maternal weight emergency ***
ggplot(bb_df,aes(x=as.character(Stage),y=bmipct,group=emergency_CS,fill=emergency_CS))+geom_smooth(aes(color=emergency_CS), size=1,se=FALSE,method="loess")+theme_bw()+scale_y_continuous(limits = c(0, 100))+facet_grid(~ppbmi_c, scales = "free")+theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank())
ggsave("mother_overweight_emCD.pdf",plot=last_plot(),width = 8, height = 3, dpi = 300)
#==Fig. S1 children birth weight emergency ***
ggplot(bb_df,aes(x=as.character(Stage),y=bmipct,group=emergency_CS,fill=emergency_CS))+geom_smooth(aes(color=emergency_CS), size=1,se=FALSE,method="loess")+theme_bw()+scale_y_continuous(limits = c(0, 100))+facet_grid(~Birthweight_3class, scales = "free")+theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank())
ggsave("children_birthweight_emCD.pdf",plot=last_plot(),width = 8, height = 3, dpi = 300)


#====Figure 2j====
aa <- read.table("all_metadata_0610.txt",header=T,row.names = 1,sep="\t")
aa <- aa[aa$everOW %in% c("Yes", "No"), ]
df_unique <- aa[!duplicated(aa$vid), ]
factor_df <- df_unique[, c("cgender","crace","cethnicity","Birthweight_3class","breastfedfirstyr","formulafirstyr","masthma","mstat","mincome","gestageweeks_b","site")]

# matrix to save chi-square test results
chisq_matrix_r <- matrix(NA, ncol = ncol(factor_df), nrow = ncol(factor_df))
chisq_matrix_p <- matrix(NA, ncol = ncol(factor_df), nrow = ncol(factor_df))

for (i in 1:ncol(factor_df)) {
  for (j in 1:ncol(factor_df)) {
    cross_table <- table(factor_df[, i], factor_df[, j])
    chisq_matrix_r[i, j] <- chisq.test(cross_table)$statistic
    chisq_matrix_p[i, j] <- chisq.test(cross_table)$p.value
  }
}
# formating
colnames(chisq_matrix_r) <- names(factor_df)
rownames(chisq_matrix_r) <- names(factor_df)
colnames(chisq_matrix_p) <- names(factor_df)
rownames(chisq_matrix_p) <- names(factor_df)

color_palette <- colorRampPalette(c("blue", "white", "red"))(100)

# significance
significant <- chisq_matrix_p < 0.01
visual_matrix <- chisq_matrix_r
visual_matrix[!significant] <- NA

heatmap <- pheatmap(log(visual_matrix),
                    color = color_palette,
                    cluster_rows = FALSE,
                    cluster_cols = FALSE,
                    na_col = "white",
                    display_numbers = TRUE,
                    number_color = "black",
                    fontsize_number = 8,
                    filename = "chi-square statistic new.pdf", 
                    width = 8,
                    height = 6, 
                    res = 300)  


#====Figure 3a====
#"pcoa.pdf.pc" was generated by using "PM_Pcoa.R" with the command: "Rscript PM_Pcoa.R -d child-distance-matrix-modified-01292025.tsv -m child-metadata-modified-updated-01292025 -o pcoa.pdf".
#statistic results ("Bdiversity_results_under_diff_ages") were generated by using "Rscript_Betadiversity.R" (PERMANOVA test) with the command: "Rscript Rscript_Betadiversity.R -d child-distance-matrix-modified-01292025.tsv -m child-metadata-modified-updated-01292025 -o Bdiversity_results".

pcoa_data <- read.table("pcoa.pdf.pc",header = T, row.names = 1,sep="\t")
meta_data <- read.table("child-metadata-modified-updated-01292025",header = T, row.names = 1,sep="\t")

# merging data
data <- merge(pcoa_data, meta_data, by = "row.names")
rownames(data) <- data$Row.names
data <- data[,-1]

# scatter plot, based on stage
ggplot(data, aes(x = PC1, y = PC2, color = emergency_CS)) +
  geom_point() +
  stat_ellipse(aes(fill = emergency_CS), geom = "polygon", alpha = 0.2) +
  facet_grid(~Stage) +
  xlim(x=c(-0.5,0.8))+
  labs(x = "PC1 (9.05%)", y = "PC2 (2.11%)") +
  theme_classic()

ggsave("PCoA_emergencyCS_all.pdf",plot = last_plot(),width=15,height=3)

#====Figure 3b, 3c====
subset_data <- data[data$cgender == gender, ]

for (gender in c("Male", "Female")) {
  subset_data <- data[data$cgender == gender, ]
  
  p <- ggplot(subset_data, aes(x = PC1, y = PC2, color = emergency_CS)) +
    geom_point() +
    stat_ellipse(aes(fill = emergency_CS), geom = "polygon", alpha = 0.2) +
    facet_grid(~Stage) +
    xlim(x=c(-0.5,0.8))+
    labs(x = "PC1 (9.05%)", y = "PC2 (2.11%)", title = paste("cgender:", gender)) +
    theme_classic()
  
  ggsave(paste0("PCoA_emergencyCS_", gender, ".pdf"), plot = p, width = 15, height = 3)
}

#====Figure 4a====
#"RandomForestRestus_all_10cv.txt" and "RandomForestRestus_gender_10cv.txt" was generated by R script "RF modeling.R"

rfresult <- read.table("RandomForestRestus_all_10cv.txt",header = T,row.names = 1,sep="\t")
bothresult <- rfresult[which(rfresult$birthmode=="a"),]
bothresult$OWat_numeric <- as.numeric(gsub("\\D", "", bothresult$OWat))
ggplot(bothresult,aes(x=OWat_numeric,y=errorv1),fill=OWat_numeric)+geom_boxplot(aes(group=OWat_numeric))+theme_bw()+geom_smooth(method="loess",span=0.2)+ylim(c(0,1))
ggsave("Random_Forest_results_agecombined_all_AUC.pdf",plot = last_plot(),width = 10, height = 10 / 1.618)

#====Figure 4b====
vcresults <- rfresult[which(rfresult$birthmode=="v" | rfresult$birthmode=="c"),]
ggplot(vcresults,aes(x=OWat,y=errorv1),group=birthmode)+geom_boxplot(aes(color=birthmode),trim = FALSE)+theme_bw() +geom_smooth(aes(group=birthmode,color=birthmode),method="loess",span=0.2)+ylim(c(0,1))
ggsave("Random_Forest_results_birthmode_agecomboined_AUC.pdf",plot = last_plot(),width = 10, height = 10 / 1.618)

#====Figure 4c====
rfresult <- read.table("RandomForestRestus_gender_10cv.txt",header = T,row.names = 1,sep="\t")
vcresults <- rfresult[which(rfresult$birthmode=="v" | rfresult$birthmode=="c"),]
ggplot(vcresults,aes(x=OWat,y=errorv1),group=birthmode)+geom_boxplot(aes(color=birthmode),trim = FALSE)+theme_bw() +geom_smooth(aes(group=birthmode,color=birthmode),method="loess")+facet_grid(~gender)
ggsave("Random_Forest_results_birthmode_gender_AUC.pdf",plot = last_plot(),width = 10, height = 10 / 1.618)

#====Figure 5====
#conceptual figure, data ("Pairwise.Wilcox.test.GMPT.xlsx") was generated by the bellowing code:

counttable <- read.table("qiime2_all_abd.txt",header=T,row.names=1,sep="\t")
metatable <- read.table("meta_for_GMPT.txt",header=T,row.names=1,sep="\t")

#======wilcoxon test for all factors in the metadata
valid_factors <- sapply(metatable, function(x) length(unique(x)) > 2) # remove factor with one category
metatable <- metatable[, valid_factors]

n <- dim(metatable)[2] #feature number
output <- data.frame(colnames(counttable)) 

for (l in 1:n){ #first layer of loop for factors in the metadata
  print(l)
  pvalues <- c()
  for (m  in 1:dim(counttable)[2]) { #second layer of loop for features
    metatable['tmp'] <- counttable[,m] #merging feature to to metadata table
    temptable <- na.exclude(metatable[,c(l,n+1)]) #remove NA and generate a new table 
    pvalues <- c(pvalues,pairwise.wilcox.test(temptable[,2],temptable[,1],p.adjust="none")$p.value) #wilcox test
  }
  output <- cbind(output,pvalues)
  #   }
}
colnames(output) <- colnames(metatable)
write.table(output,file="Pairwise.Wilcox.test.GMPT.txt",quote=F,row.names=F,col.names = T,sep="\t")



