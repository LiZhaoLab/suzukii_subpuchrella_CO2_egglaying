#QPCR 8 2 2023

library(tidyverse)
library("RColorBrewer")
library(cowplot)

#display.brewer.all(colorblindFriendly = T)
#brewer.pal(n= 9, name = "Purples")


theme_ruta <- function(){
  
  theme_bw() %+replace%    #replace elements we want to change
    
    theme(
      #grid elements
      panel.border= element_blank())+
    theme(plot.background = element_blank(),
          legend.position="none",
          axis.title.x = element_blank(),
          panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          axis.line.y = element_line(size = 0.5), 
          axis.text.x = element_text(angle = 20, face = "italic", color = "black"),axis.text.y = element_text( face="plain", color="black", angle=0))
  




palette2 <- c("#FFAE1A","#0099CC","#000000")
antennae <- read.csv("../data/Head_antennae_Gr63a_TBP_results_head_and_antennae.csv", stringsAsFactors = F) %>% 
  mutate(RQ = as.numeric(RQ))

plot_antenna <- antennae %>% filter(tissue == "antennae") %>% ggplot(aes(x = species, y = RQ, fill = species)) +
  scale_fill_manual(values=palette2) +
  theme_classic() + 
  geom_jitter(size=3, alpha=1, shape=21,position=position_jitter(0.05), show.legend = FALSE)+
  stat_summary(fun.data=mean_se, fun.args = list(mult=1),geom="errorbar", color="black", width=0.2) +
  stat_summary(fun.y=mean,geom='point', color="black") +
  theme_ruta() +
  theme(aspect.ratio=1)

save_plot("../figures/qpcr_head_antennae_rna_suz_sub_mel_se_9_9_2023.pdf",plot_antenna,  base_width = 3.5, base_height= 2.5)
ggsave("../qPCR_lishu/qpcr_head_antennae_rna_suz_sub_mel_se_9_9_2023.pdf", width = 7, height = 7, units = "cm")
