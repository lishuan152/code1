rm(list = ls())
setwd("")
otu <- read.delim('zj-otu1.txt', row.names = 1, stringsAsFactors = FALSE)
head(otu)
otu <- data.frame(t(otu))
group <- read.delim('xj-otu分组.txt', stringsAsFactors = FALSE)
head(group)
install.packages("vegan")
library(vegan)
seed <- sample(.Machine$integer.max, size=1)
seed
set.seed(seed)
adonis_group <- adonis2(otu~group, group, distance = 'bray', permutations = 999)
adonis_group
bray_dis <- vegdist(otu, method = 'bray')
pcoa <- cmdscale(bray_dis, k = 3, eig = TRUE)
pcoa_exp <- pcoa$eig / sum(pcoa$eig[pcoa$eig > 0])
pcoa1 <- paste0('PCoA1: ', round(100*pcoa_exp[1], 2), '%')
pcoa2 <- paste0('PCoA2: ', round(100*pcoa_exp[2], 2), '%')
site <- data.frame(pcoa$point)[1:2]
site$sample <- rownames(site)
site <- merge(site, group, by = 'sample')
names(site)[2:3] <- c('pcoa1', 'pcoa2')
install.packages("ggplot2")
install.packages("ggrepel")
library(ggplot2)
library(ggrepel)
p <- ggplot(data = site) + 
  geom_point(aes(x = pcoa1, y = pcoa2, color = group), size = 2) + 
  geom_text_repel(aes(x = pcoa1, y = pcoa2, label = sample, color = group), size = 4,
  box.padding = unit(0.4, 'lines'), max.overlaps = 40,show.legend = FALSE) + 
  scale_color_manual(limits = c('A', 'B','C'), values = c("#EB7C68","#F8BA4F","#47BBC6")) + 
  theme(panel.grid = element_blank(), panel.background = element_blank(),
        axis.line = element_line(color = 'black'), legend.key = element_blank()) + 
        labs(x = pcoa1, y = pcoa2, color =group)
p