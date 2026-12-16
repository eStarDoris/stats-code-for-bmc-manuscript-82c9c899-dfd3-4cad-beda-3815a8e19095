# 0 Environment, working directory, and packages----
# Clean the environment
rm(list = ls())

# Set the working directory
mypath <- dirname(rstudioapi::getSourceEditorContext()$path)
setwd(mypath)

# Install the packages
if(!require(pacman))install.packages("pacman")
library(pacman)
p_load(rio,tidyverse,skimr,dplyr,tidyr,RColorBrewer,ggplot2,ggsankey)
# install.packages("remotes")
# remotes::install_github("davidsjoberg/ggsankey")
library(ggsankey)

file.date <- format(Sys.Date(), "%Y%m%d")
file.time <- format(Sys.time(), "%H%M%S")
project <- 'Fs'
PI <- 'WKX'
file.suffix <- paste0(project, '_', PI, '_', file.date, '_', file.time)

# 00 Load the data and declare the variables----
list.files()
data <- import("20251213_Stat_data.xlsx")
names(data)
data$FS_Binary <- ifelse(data$FS_Class == '1',0,1)
factor.col.names <- c("AI_Class","FS_Binary","GroundTruth_Class")
data[,factor.col.names] <- lapply(data[,factor.col.names], as.factor)


# 02 Sanky plot----
data.sankey <- data[,c("FS_Binary","GroundTruth_Class","AI_Class")]
names(data.sankey) <- c("FrozenSectioPathology", "GroundTruth","AIModel")
data.sankey$GroundTruth <- ifelse(data.sankey$GroundTruth==0, "non-IAC","IAC")
data.sankey$AIModel <- ifelse(data.sankey$AIModel=="0", "AI_neg", "AI_pos")
data.sankey$FrozenSectioPathology <- ifelse(data.sankey$FrozenSectioPathology == "0",
                                            "FS_neg", "FS_pos")

Totalcount <- nrow(data.sankey)

df <- data.sankey %>%
  make_long(`FrozenSectioPathology`,  `GroundTruth`,`AIModel`)


dagg <- df %>% 
  dplyr::group_by(node) %>% 
  tally()

dagg <- dagg %>% 
  dplyr::group_by(node) %>% 
  dplyr::mutate(pct = n/Totalcount)

df2 <- merge(df, dagg, by.x = "node", by.y = "node", all.x = T)

display.brewer.pal(12,"Set3")
mycolor <- brewer.pal(12,"Set3")
mycolor
# 绘图
ggplot(df2, aes(x = x,
                     next_x = next_x,
                     node = node,
                     next_node = next_node,
                     fill = factor(node),
                label = paste0(node,
                               "\n n=", n))
             )+ 
  scale_fill_manual(values = c(mycolor[3],mycolor[10],"#d62728","#2ca02c",mycolor[5],mycolor[12]),aesthetics = "fill")+
  geom_sankey(flow.alpha = 0.5,
                       node.color = "gray40",
                       show.legend = T) + 
  geom_sankey_label(size = 3, color = "black", fill = "white", hjust = -0.1)+ 
  theme_bw() + 
  theme(legend.position = "none") + 
  theme(axis.title = element_blank(),
                 axis.text.y = element_blank(),
                 axis.ticks = element_blank())+
  theme(plot.title = element_text(hjust = 0.5),
        panel.grid = element_blank())+
  # scale_fill_viridis_d(option = "inferno") #改变填充的颜色
  labs(title = "Consistency between FS and AI with the Ground Truth Pahtology")+ 
  labs(fill = "")+ 
  theme(panel.border= element_blank())+
  scale_x_discrete(labels = c("Frozen Section Pathology", "Ground Truth Pathology","AI Model"))
ggsave(paste0("Figure_2c_Consistency_FS_AI_", file.suffix,".png"),
       height = 5, width = 8, dpi = 300, bg = "white")

