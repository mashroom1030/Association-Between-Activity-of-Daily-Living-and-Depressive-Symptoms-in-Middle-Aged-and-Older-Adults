# ---------------------------------------------------------
# Network Analysis
# ---------------------------------------------------------

library(glmnet) # for regularized regressions
library(qgraph) # for plotting networks
library(gridExtra) # for plotting multiple figures simultaneously
library(ggplot2) 
library(dplyr)
library(bootnet) # for parameter accuracy/stability and difference tests
library(networktools) # for bridge centrality
library(igraph) # for spinglass community detection
library(dplyr)
library(parallel)
library(lavaan) #Full Information Maximum Likelihood (FIML) 
library(colorspace)
library(grid)
library(doParallel) # for parallel computing for cv.glmnet
library(psychonetrics) # time-series data, panel data
library(farver)
library(glmnet)
library(ggpubr)
library(readxl)
## ---------------------------------------------------------
## Load data and interpolate missing values
## ---------------------------------------------------------
Data <- read.csv("XXXX/XXX.csv") #Load data
names(Data)
str(Data)
Data <- Data %>%
  select(
    # BADL 2011
    `BADL.1_2011`, `BADL.2_2011`, `BADL.3_2011`, `BADL.4_2011`, `BADL.5_2011`, `BADL.6_2011`,
    # IADL 2011
    `IADL.1_2011`, `IADL.2_2011`, `IADL.3_2011`, `IADL.4_2011`, `IADL.5_2011`,
    # Depression 2011
    `Dep.1_2011`, `Dep.2_2011`, `Dep.3_2011`, `Dep.4_2011`, `Dep.5_2011`,
    `Dep.6_2011`, `Dep.7_2011`, `Dep.8_2011`, `Dep.9_2011`, `Dep.10_2011`,
    
    # BADL 2013
    `BADL.1_2013`, `BADL.2_2013`, `BADL.3_2013`, `BADL.4_2013`, `BADL.5_2013`, `BADL.6_2013`,
    # IADL 2013
    `IADL.1_2013`, `IADL.2_2013`, `IADL.3_2013`, `IADL.4_2013`, `IADL.5_2013`,
    # Depression 2013
    `Dep.1_2013`, `Dep.2_2013`, `Dep.3_2013`, `Dep.4_2013`, `Dep.5_2013`,
    `Dep.6_2013`, `Dep.7_2013`, `Dep.8_2013`, `Dep.9_2013`,`Dep.10_2013`,
    
    # Covariates（注意大小写要和 names(Data) 完全一致）
    `Sex`, `Age`, `Education`, `Employment`, `Marital`,
    `Children`, `Smoke`, `Drink`, `Life.satisfaction`
  )
ncol(Data)

summary(Data)
names(Data) <- c(
  # BADL 2011
  "BADL_1_2011", "BADL_2_2011", "BADL_3_2011", "BADL_4_2011", "BADL_5_2011", "BADL_6_2011",
  # IADL 2011
  "IADL_1_2011", "IADL_2_2011", "IADL_3_2011", "IADL_4_2011", "IADL_5_2011",
  # Depression 2011
  "Dep_1_2011", "Dep_2_2011", "Dep_3_2011", "Dep_4_2011", "Dep_5_2011",
  "Dep_6_2011", "Dep_7_2011", "Dep_8_2011", "Dep_9_2011", "Dep_10_2011",
  
  # BADL 2013
  "BADL_1_2013", "BADL_2_2013", "BADL_3_2013", "BADL_4_2013", "BADL_5_2013", "BADL_6_2013",
  # IADL 2013
  "IADL_1_2013", "IADL_2_2013", "IADL_3_2013", "IADL_4_2013", "IADL_5_2013",
  # Depression 2013
  "Dep_1_2013", "Dep_2_2013", "Dep_3_2013", "Dep_4_2013", "Dep_5_2013",
  "Dep_6_2013", "Dep_7_2013", "Dep_8_2013", "Dep_9_2013", "Dep_10_2013",
  
  # Covariates
  "Sex", "Age", "Education", "Employment", "Marital",
  "Children", "Smoke", "Drink", "Life_satisfaction"
)
summary(Data)

# reorder variables
Datacov11_13 <- Data %>%
  select(
    # Year 2011
    BADL_1_2011, BADL_2_2011, BADL_3_2011, BADL_4_2011, BADL_5_2011, BADL_6_2011,
    IADL_1_2011, IADL_2_2011, IADL_3_2011, IADL_4_2011, IADL_5_2011,
    Dep_1_2011, Dep_2_2011, Dep_3_2011, Dep_4_2011, Dep_5_2011,
    Dep_6_2011, Dep_7_2011, Dep_8_2011, Dep_9_2011, Dep_10_2011,
    
    # Year 2013
    BADL_1_2013, BADL_2_2013, BADL_3_2013, BADL_4_2013, BADL_5_2013, BADL_6_2013,
    IADL_1_2013, IADL_2_2013, IADL_3_2013, IADL_4_2013, IADL_5_2013,
    Dep_1_2013, Dep_2_2013, Dep_3_2013, Dep_4_2013, Dep_5_2013,
    Dep_6_2013, Dep_7_2013, Dep_8_2013, Dep_9_2013, Dep_10_2013,
    
    # Covariates
    Sex, Age, Education, Employment, Marital, Children, Smoke, Drink, Life_satisfaction
  )
summary(Datacov11_13)

#text for legends (to keep track of what each variable is)
longlegend_BADL <- c(
  "BADL1: Any difficulty in dressing",
  "BADL2: Any difficulty in bathing or showering",
  "BADL3: Any difficulty in eating",
  "BADL4: Any difficulty in getting in/out of bed",
  "BADL5: Any difficulty in using the toilet",
  "BADL6: Any difficulty in managing urination and bowel movements"
)

labels_BADL <- paste0("BADL", 1:6)

shortnames_BADL <- c("dressing", "bathing", "eating", "bed", "toilet", "continence")

longlegend_IADL <- c(
  "IADL1: Any difficulty in preparing meals",
  "IADL2: Any difficulty in shopping",
  "IADL3: Any difficulty in managing money",
  "IADL4: Any difficulty in taking medication",
  "IADL5: Any difficulty in doing household chores"
)

labels_IADL <- paste0("IADL", 1:5)

shortnames_IADL <- c("meals", "shopping", "money", "medication", "chores")

longlegend_Dep <- c(
  "Dep1: I was bothered by things that don’t usually bother me",
  "Dep2: I had trouble keeping my mind on what I was doing",
  "Dep3: I felt depressed",
  "Dep4: I felt everything I did was an effort",
  "Dep5: I felt hopeful about the future (R)",
  "Dep6: I felt fearful",
  "Dep7: My sleep was restless",
  "Dep8: I was happy (R)",
  "Dep9: I felt lonely",
  "Dep10: I could not get 'going'"
)

labels_Dep <- paste0("Dep", 1:10)

shortnames_Dep <- c(
  "bothered", "concentration", "depressed", "effort",
  "hopeful(R)", "fearful", "sleep", "happy(R)", "lonely", "not going"
)


# ============================================================
# Node label descriptions
# ============================================================


brieflegend <- c(
  # BADL
  "BADL1: Dressing",
  "BADL2: Bathing/Showering",
  "BADL3: Eating",
  "BADL4: Getting in/out of bed",
  "BADL5: Using the toilet",
  "BADL6: Managing urination/bowel",
  
  # IADL
  "IADL1: Preparing meals",
  "IADL2: Shopping",
  "IADL3: Managing money",
  "IADL4: Taking medication",
  "IADL5: Doing household chores",
  
  # Depression
  "Dep1: Bothered by things",
  "Dep2: Trouble keeping mind on task",
  "Dep3: Felt depressed",
  "Dep4: Everything an effort",
  "Dep5: Hopeful about the future (R)",
  "Dep6: Felt fearful",
  "Dep7: Sleep restless",
  "Dep8: Happy (R)",
  "Dep9: Felt lonely",
  "Dep10: Could not get going"
)

############################################################
## Cross-Lagged Network Models
############################################################
### Set number of covariates
numCovar <- 9
### Set number of symptoms
k_BADL <- 6
k_IADL <- 5
k_Dep  <- 10
k <- k_BADL + k_IADL + k_Dep 

adjMatCov11_13 <- matrix(0, (numCovar + k), (numCovar + k))

## Estimate CLPN for 16_18
for (i in 1:k){
  set.seed(17)
  x <- as.matrix(Datacov11_13[, c(1:k, (k*2+1):(k*2+numCovar))])
  y <- as.numeric(Datacov11_13[[k + i]])
  lassoregCov11_13 <- cv.glmnet(
    x, y,
    family = "gaussian",
    alpha = 1,
    standardize = TRUE)
  
  lambdaCov11_13 <- lassoregCov11_13$lambda.min
  adjMatCov11_13[1:(numCovar + k), i] <-coef(lassoregCov11_13, s = lambdaCov11_13, exact = FALSE)[2:(numCovar + k + 1)]}

# Remove covariates from adjacency matrix
adjMat11_13 <- adjMatCov11_13[1:k, 1:k]

## Save and plot autoregressive edges
ARedges11_13 <- diag(adjMat11_13)
ARedges11_13
write.csv(ARedges11_13, "XXXX/XXX.csv", row.names = FALSE)
mean_AR <- mean(ARedges11_13, na.rm = TRUE)
cat("Mean autoregressive edge =", mean_AR, "\n")

### Save the autoregressive edges
ARedges11_13 <- diag(adjMat11_13)

### Make df for ggplot
ARedges <- data.frame(Symptom=rep(factor(brieflegend, 
                                         levels=rev(brieflegend)), 1),
                      Network=c(rep("T1 -> T2 Network", k)),
                      ARedge=c(ARedges11_13))
ARedges  #Generate values
ARedges$Network <- factor(ARedges$Network, levels=c("T1 -> T2 Network"))

### Plot autoregressive edges as a line graph
ggplot(ARedges, aes(x=Symptom, y=ARedge, group=Network)) +
  geom_path(aes(lty=Network)) +
  geom_point(aes(group=Network), shape=21, size=3) +
  coord_flip() +
  ylab("Autoregressive Edge") + xlab("Depressive Symptom") + 
  #labs (title="Figure S3. Autoregressive edges") +
  scale_fill_manual(values=c('#E69F00', '#56B4E9', '#009E73')) +
  scale_color_manual(values=c('#E69F00', '#56B4E9', '#009E73')) +
  # scale_y_continuous(expand = c(0, 0), limits = c(0,2)) + # to make bars start at 0
  guides(lty=guide_legend(order=1), # set the order of the legends
         fill=guide_legend(order=2), 
         col="none") +
  theme_bw() +
  theme(text=element_text(color="black"),
        plot.title=element_text(size=14, color="black", hjust=.5, face="bold"),
        axis.text=element_text(size=12, color="black"),
        axis.title=element_text(size=14, color="black", face="bold"),
        legend.title=element_text(size=12, face="bold"),
        legend.text=element_text(size=12, color="black"))

LabwArrow.11_13 <- expression("T1" %->% "T2 Network") 
## mean of AR edges
mean(ARedges11_13) ## 0.1173996

## ---------------------------------------------------------------------------------------
## Plot the CLPNs
## ---------------------------------------------------------------------------------------
## Plot CLPN with all cross-lagged edges
node_labels <- c(
  paste0("BADL", 1:6),
  paste0("IADL", 1:5),
  paste0("Dep", 1:10)
)

layout(matrix(c(1,2), nrow=1), widths=c(2,1), heights=1)
plotAR.11_13 <- qgraph(adjMat11_13, labels=node_labels, 
                       legend=F, 
                       asize=5, #minimum = 0,  maximum = 0.1,
                       vsize=8, label.cex=2, theme="colorblind",edge.labels = FALSE)
#title(LabwArrow.11_13, line=2, cex.main=1.5)

par(mar = c(3, 0, 3, 0))
k_Function <- k_BADL + k_IADL  # Number of functional disability nodes
plot(x = c(0, 1), y = c(1, 25), ann = FALSE, bty = "n", type = "n", xaxt = "n", yaxt = "n")
#   BADL+IADL = Orange（#E69F00）
#   Depression = Blue（#56B4E9）
points(
  x = rep(0, k), y = k:1, pch = 16, cex = 1,
  col = c(rep('#E69F00', k_Function),  # BADL + IADL 
          rep('#56B4E9', k_Dep))       # Depression
)

text(
  x = .05, y = (k+1):1,
  c("Domains",
    rep("Functional Disability", k_Function),  
    rep("Depression", k_Dep)),
  adj = c(0, .5), cex = 1.2, col = "black"
)

adjMatnoAR11_13 <- adjMat11_13
diag(adjMatnoAR11_13) <- 0 # Set autoregressive paths to zero for visualization 
adjMatnoAR11_13
layout(matrix(c(1,2), nrow=1), widths=c(2,1), heights=1)
plotAR.11_13 <- qgraph(adjMatnoAR11_13, labels=node_labels, 
                       legend=F,
                       asize=5, #minimum = 0,  maximum = 0.1,
                       vsize=8, label.cex=2, theme="colorblind")
#title(LabwArrow.11_13, line=2, cex.main=1.5)
par(mar = c(3,0,3,0)) 
plot(x=c(0, 1), y=c(1, 25), ann = F, bty = 'n', type = 'n', xaxt = 'n', yaxt = 'n')
### add bullet points colored by domain
points(x=rep(0,8), y=8:1, pch=16, cex=1,col=rep('#56B4E9', 8))
### add node names
text(x=.05, y=9:1, c("Depressive Symptom", brieflegend[1:8]), 
     adj=c(0,.5), cex=1.3, col="black", font=c(1.5, rep(1,8)))

############################################################
## Compute and plot centrality
############################################################
inEI  <- centrality(adjMatnoAR11_13)$InExpectedInfluence
outEI <- centrality(adjMatnoAR11_13)$OutExpectedInfluence
write.csv(inEI,  file = "XXXX/XXX/inEI.csv",  row.names = TRUE)
write.csv(outEI, file = "XXXX/XXX/outEI.csv", row.names = TRUE)

## Centrality plot
centPlot11_13 <- centralityPlot(
  adjMatnoAR11_13, 
  include = c("OutExpectedInfluence","InExpectedInfluence"),
  labels = brieflegend,
  scale = "z-scores",
  decreasing = TRUE
)
centPlotdf11_13 <- centPlot11_13$data
centPlotdf11_13$measure <- factor(
  centPlotdf11_13$measure,
  levels = c("OutExpectedInfluence","InExpectedInfluence"),
  labels = c("Out-Expected Influence","In-Expected Influence")
)

k_Function <- k_BADL + k_IADL    # Number of BADL + IADL nodes
k_Dep <- k_Dep                   # Number of depression nodes
total_k <- k_Function + k_Dep    # Total number of nodes

centPlotdf11_13$Domain <- c(rep("Functional Disability", k_Function),
                            rep("Depression", k_Dep))

ggplot(centPlotdf11_13, aes(x = value, y = node, group = measure)) +
  geom_path(aes(lty = measure), lineend = "butt", linejoin = "round") +
  geom_point(aes(fill = Domain), shape = 21, size = 3, stroke = 0.6) +
  scale_fill_manual(values = c("Functional Disability" = "#E69F00",
                               "Depression" = "#56B4E9")) +
  labs(
    x = "Cross-Lagged Centrality (z-scored)",
    y = "Nodes",
    fill = "Domain",
    lty  = "Centrality Measure"
  ) +
  theme_bw() +
  theme(
    panel.grid.minor = element_blank(),
    axis.text.y = element_text(size = 11, color = "black"),
    axis.text.x = element_text(size = 11, color = "black"),
    axis.title  = element_text(size = 13, face = "bold"),
    legend.position = "right",
    legend.text  = element_text(size = 10),
    legend.title = element_text(size = 12, face = "bold")
  )

############################################################
## Custom function for estimating network using bootnet
############################################################

## Set number of covariates
numCovar <- 9
## Set number of symptoms
k_BADL <- 6
k_IADL <- 5
k_Dep  <- 10
k <- k_BADL + k_IADL + k_Dep 

CLPN <- function(data) {
  ## create empty adjacency matrix
  adjMatCovCLPN <- matrix(0, k+numCovar, k+numCovar) 
  ## run CLPN loop to do series of nodewise regularized regressions
  for (i in 1:k) {
    # set.seed(1) # commented out so that it doesn't give the same answer every time when bootstrapping
    lassoreg <- cv.glmnet(x=as.matrix(data[,c(1:k,(k*2+1):(k*2+numCovar))]), 
                          y=data[,(k+i)], nfolds=10,
                          family="gaussian", alpha=1, standardize=TRUE, parallel=TRUE)
    lambda <- lassoreg$lambda.min
    ## paste coefficients into adjacency matrix
    adjMatCovCLPN[1:(k+numCovar),i] <- coef(lassoreg, s=lambda, exact=FALSE)[2:(k+numCovar+1)]
  }
  ## remove covariates from adjacency matrix
  adjMatCLPN <- adjMatCovCLPN[1:k, 1:k]
  return(adjMatCLPN)
}

## Estimate networks in bootnet (for bootstrapping)
#set.seed(1)
names(Datacov11_13) <- gsub(" ", "_", names(Datacov11_13))
Datacov11_13 <- as.data.frame(Datacov11_13)
Datacov11_13[] <- lapply(Datacov11_13, function(x) suppressWarnings(as.numeric(x)))
net11_13 <- estimateNetwork(Datacov11_13, fun=CLPN, labels=node_labels, directed=T)
sum(net11_13$graph!=0) - sum(diag(net11_13$graph)!=0) # number of non-zero cross-lagged edges 275

#####-------Estimate edge weight CIs using non-parametric bootstrap------#####

#set.seed(1)
Boot11_13 <- bootnet(net11_13, type="nonparametric", nBoots=1000,  directed=T,
                     statistics=c("edge","outExpectedInfluence","inExpectedInfluence"),
                     ncores=4)  

## Create labels for plots with arrows in them
# LabwArrow16_18 <- expression("T1" %->% "T2 Network") 

## Plot edge weight CIs 
annotate_figure(#ggarrange(
  plot(Boot11_13, order="sample", labels=F, legend=F, meanColor=NA) + 
    xlab("Edge Weight ") + #ggtitle(LabwArrow16_18) + 
    theme(plot.title=element_text(hjust=0.5, size=12, face="bold"),
          strip.text=element_blank(), # remove "edge" header
          axis.text.x=element_text(size=8)))#,ncol=2, nrow=1, common.legend=T, legend="bottom")

#####-------Estimate centrality stability using case-drop bootstrap-------#####

#set.seed(1)
caseBoot11_13 <- bootnet(net11_13, type="case", nBoots=1000, directed=T,
                         statistics=c("outExpectedInfluence","inExpectedInfluence"))

## Compute CS-coefficients
corStability(caseBoot11_13)
plot(caseBoot11_13, statistics=c("outExpectedInfluence","inExpectedInfluence"))

## Edge weights difference test
plot(Boot11_13, "edge", plot="difference", onlyNonZero=T, order="sample") 
edgeDiffTest11_13<-plot(Boot11_13, "edge", plot="difference", onlyNonZero=T, order="sample") 
edgeDiffTest11_13
Boot11_13

## Centrality difference tests
plot(Boot11_13, "outExpectedInfluence", plot="difference", order="sample")
plot(Boot11_13, "inExpectedInfluence", plot="difference", order="sample")

############################################################
## Summary of CLPN and strongest edges
############################################################

sum(adjMatnoAR11_13!=0) # number of nonzero cross-lagged edges (277)
sum(adjMatnoAR11_13<0) # number of negative cross-lagged edges (38)
sum(adjMatnoAR11_13>0) # number of positive cross-lagged edges (239)
sum(adjMatnoAR11_13>0) / sum(adjMatnoAR11_13!=1) # percentage of edges that were positive (0.5419501)

apply(adjMatnoAR11_13, 1, function(x) sum(x!=0)) # number of nonzero OUTGOING edges per Sx
apply(adjMatnoAR11_13, 2, function(x) sum(x!=0)) # number of nonzero INCOMING edges per Sx

res.11_13 <- order(adjMatnoAR11_13, decreasing = T)[seq_len(50)]
pos.11_13 <- arrayInd(res.11_13, dim(adjMatnoAR11_13), useNames = TRUE)
posWithLabs.11_13 <- data.frame(nodeOut=brieflegend[pos.11_13[,1]], 
                                nodeIn=brieflegend[pos.11_13[,2]],
                                value=adjMatnoAR11_13[res.11_13])
posWithLabs.11_13  ##Identify the strongest edges
write.csv(posWithLabs.11_13, file = "XXXX/XXX/edge.csv")



# ============================================================
#  Save all figures as PDF
# ============================================================

# 1️⃣ Automatically create output directory
out_dir <- "XXXX/XXX/charls"
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

# ------------------------------------------------------------
# 2️⃣ Autoregressive edges
# ------------------------------------------------------------
pdf(file.path(out_dir, "ARedges_2011_2013.pdf"), width = 8, height = 6)
ggplot(ARedges, aes(x=Symptom, y=ARedge, group=Network)) +
  geom_path(aes(lty=Network)) +
  geom_point(aes(group=Network), shape=21, size=3) +
  coord_flip() +
  ylab("Autoregressive Edge") + xlab("Depressive Symptom") +
  scale_fill_manual(values=c('#E69F00', '#56B4E9', '#009E73')) +
  scale_color_manual(values=c('#E69F00', '#56B4E9', '#009E73')) +
  guides(lty=guide_legend(order=1),
         fill=guide_legend(order=2), 
         col="none") +
  theme_bw() +
  theme(text=element_text(color="black"),
        plot.title=element_text(size=14, color="black", hjust=.5, face="bold"),
        axis.text=element_text(size=12, color="black"),
        axis.title=element_text(size=14, color="black", face="bold"),
        legend.title=element_text(size=12, face="bold"),
        legend.text=element_text(size=12, color="black"))
dev.off()

# ------------------------------------------------------------
# 3️⃣ Network plots (with and without autoregressive edges)
# ------------------------------------------------------------
library(qgraph)
library(scales)

labels_for_nodes <- c(paste0("BADL",1:6), paste0("IADL",1:5), paste0("Dep",1:10))
rownames(adjMat11_13) <- colnames(adjMat11_13) <- labels_for_nodes
node_colors_vec <- ifelse(grepl("^(BADL|IADL)", labels_for_nodes), "#A7C957", "#F4A6B1")  # ADL绿 / Dep粉
mat_square <- adjMat11_13
edge_colors_mat <- ifelse(mat_square > 0, "#6095ce", "#e87d72")   # 蓝=正，红=负
w_vec  <- abs(as.vector(mat_square)); w_vec[!is.finite(w_vec)] <- 0
a_vec  <- rescale(w_vec, to = c(0.15, 1))                        # 透明度 0.15–1
col_vec <- as.vector(edge_colors_mat)
col_alpha_vec <- mapply(function(c,a) adjustcolor(c, alpha.f = a), col_vec, a_vec, SIMPLIFY = TRUE)
edge_colors_alpha <- matrix(col_alpha_vec, nrow = nrow(mat_square), ncol = ncol(mat_square))
brieflegend <- c(
  # ADL 
  "BADL1: Dressing","BADL2: Bathing/Showering","BADL3: Eating","BADL4: Getting in/out of bed",
  "BADL5: Using the toilet","BADL6: Managing urination/bowel",
  "IADL1: Preparing meals","IADL2: Shopping","IADL3: Managing money","IADL4: Taking medication","IADL5: Doing household chores",
  # Dep 
  "Dep1: Bothered by things","Dep2: Trouble keeping mind on task","Dep3: Felt depressed",
  "Dep4: Everything an effort","Dep5: Hopeful about the future (R)","Dep6: Felt fearful",
  "Dep7: Sleep restless","Dep8: Happy (R)","Dep9: Felt lonely","Dep10: Could not get going"
)

pdf("XXXX/XXX.pdf",
    width = 20, height = 15)
layout(matrix(c(1,2), 1, 2), widths = c(3, 1.35))

g_AR <- qgraph(
  adjMat11_13,
  layout = "spring",
  layout.par = list(springStrength = 0.2),
  repulsion = 1.20,
  labels = labels_for_nodes,
  color  = node_colors_vec,
  edge.color = edge_colors_alpha,
  directed = TRUE,
  fade = TRUE,
  asize = 2.2,
  vsize = 9,
  label.cex = NULL,
  label.scale.equal = TRUE,
  label.norm = TRUE,
  theme = "colorblind",
  legend = FALSE,
  title = "(A) CHARLS 2011→2013"
)
coords_fixed <- g_AR$layout 

par(mar = c(2, 0, 2, 0))
n_adl <- 11
n_dep <- 10
line_h <- 0.9              
pad_title <- 0.8            
pad_groups <- 3.0           

y_top <- n_adl * line_h + n_dep * line_h + pad_groups + 4
plot(x = c(0, 1), y = c(0, y_top), type = "n", ann = FALSE, bty = "n", xaxt = "n", yaxt = "n")

y_adl_title <- y_top - 0.5
y_adl_items <- y_adl_title - pad_title - (0:(n_adl-1)) * line_h

text(x = 0, y = y_adl_title, labels = "ADL", font = 2, cex = 1.35, adj = 0)
points(x = rep(0, n_adl), y = y_adl_items, pch = 16, cex = 1.15, col = "#A7C957")
text(x = 0.05, y = y_adl_items,
     labels = c(
       "BADL1: Dressing","BADL2: Bathing/Showering","BADL3: Eating",
       "BADL4: Getting in/out of bed","BADL5: Using the toilet",
       "BADL6: Managing urination/bowel",
       "IADL1: Preparing meals","IADL2: Shopping","IADL3: Managing money",
       "IADL4: Taking medication","IADL5: Doing household chores"),
     adj = c(0, 0.5), cex = 1.05)

# --- Depression 组 ---
y_dep_title <- min(y_adl_items) - pad_groups
y_dep_items <- y_dep_title - pad_title - (0:(n_dep-1)) * line_h

text(x = 0, y = y_dep_title, labels = "Depression", font = 2, cex = 1.35, adj = 0)
points(x = rep(0, n_dep), y = y_dep_items, pch = 16, cex = 1.15, col = "#F4A6B1")
text(x = 0.05, y = y_dep_items,
     labels = c(
       "Dep1: Bothered by things","Dep2: Trouble keeping mind on task","Dep3: Felt depressed",
       "Dep4: Everything an effort","Dep5: Hopeful about the future (R)","Dep6: Felt fearful",
       "Dep7: Sleep restless","Dep8: Happy (R)","Dep9: Felt lonely","Dep10: Could not get going"),
     adj = c(0, 0.5), cex = 1.05)

dev.off()

# ====== 无自回归 ======
mat_noAR <- adjMat11_13
diag(mat_noAR) <- 0  # Remove autoregressive edges
mat_square <- mat_noAR
edge_colors_mat <- ifelse(mat_square > 0, "#6095ce", "#e87d72")
w_vec  <- abs(as.vector(mat_square)); w_vec[!is.finite(w_vec)] <- 0
a_vec  <- rescale(w_vec, to = c(0.15, 1))
col_vec <- as.vector(edge_colors_mat)
col_alpha_vec <- mapply(function(c,a) adjustcolor(c, alpha.f = a),
                        col_vec, a_vec, SIMPLIFY = TRUE)
edge_colors_alpha_noAR <- matrix(col_alpha_vec,
                                 nrow = nrow(mat_square),
                                 ncol = ncol(mat_square))

pdf("XXXX/XXX/noAR.pdf",
    width = 20, height = 15)
layout(matrix(c(1,2), 1, 2), widths = c(3, 1.35))

qgraph(
  mat_noAR,
  layout = coords_fixed,              
  repulsion = 1.20,
  labels = labels_for_nodes,
  color  = node_colors_vec,
  edge.color = edge_colors_alpha_noAR,
  directed = TRUE,
  fade = TRUE,
  asize = 2.2,
  vsize = 9,
  label.cex = NULL,
  label.scale.equal = TRUE,
  label.norm = TRUE,
  theme = "colorblind",
  legend = FALSE,
  title = "(B) CHARLS (no autoregressive edges)"
)

par(mar = c(2, 0, 2, 0))

n_adl <- 11
n_dep <- 10
line_h <- 0.9               
pad_title <- 0.8            
pad_groups <- 3.0           

y_top <- n_adl * line_h + n_dep * line_h + pad_groups + 4
plot(x = c(0, 1), y = c(0, y_top), type = "n", ann = FALSE, bty = "n", xaxt = "n", yaxt = "n")


y_adl_title <- y_top - 0.5
y_adl_items <- y_adl_title - pad_title - (0:(n_adl-1)) * line_h

text(x = 0, y = y_adl_title, labels = "ADL", font = 2, cex = 1.35, adj = 0)
points(x = rep(0, n_adl), y = y_adl_items, pch = 16, cex = 1.15, col = "#A7C957")
text(x = 0.05, y = y_adl_items,
     labels = c(
       "BADL1: Dressing","BADL2: Bathing/Showering","BADL3: Eating",
       "BADL4: Getting in/out of bed","BADL5: Using the toilet",
       "BADL6: Managing urination/bowel",
       "IADL1: Preparing meals","IADL2: Shopping","IADL3: Managing money",
       "IADL4: Taking medication","IADL5: Doing household chores"),
     adj = c(0, 0.5), cex = 1.05)


y_dep_title <- min(y_adl_items) - pad_groups
y_dep_items <- y_dep_title - pad_title - (0:(n_dep-1)) * line_h

text(x = 0, y = y_dep_title, labels = "Depression", font = 2, cex = 1.35, adj = 0)
points(x = rep(0, n_dep), y = y_dep_items, pch = 16, cex = 1.15, col = "#F4A6B1")
text(x = 0.05, y = y_dep_items,
     labels = c(
       "Dep1: Bothered by things","Dep2: Trouble keeping mind on task","Dep3: Felt depressed",
       "Dep4: Everything an effort","Dep5: Hopeful about the future (R)","Dep6: Felt fearful",
       "Dep7: Sleep restless","Dep8: Happy (R)","Dep9: Felt lonely","Dep10: Could not get going"),
     adj = c(0, 0.5), cex = 1.05)

dev.off()

# ------------------------------------------------------------
# 4️⃣ Centrality plot (Out- / In-Expected Influence)
# ------------------------------------------------------------
pdf(file.path(out_dir, "Centrality_2011_2013.pdf"), width = 8, height = 6)

centPlotdf11_13$node_prefix <- sub(":.*$", "", centPlotdf11_13$node)
centPlotdf11_13$Domain <- ifelse(
  grepl("^(BADL|IADL)", centPlotdf11_13$node_prefix),
  "Functional Disability", "Depression"
)


all_nodes  <- unique(centPlotdf11_13$node)
badl_nodes <- grep("^BADL", all_nodes, value = TRUE)
iadl_nodes <- grep("^IADL", all_nodes, value = TRUE)
dep_nodes  <- grep("^Dep",  all_nodes, value = TRUE)
node_order_full <- c(badl_nodes, iadl_nodes, dep_nodes)
centPlotdf11_13$node <- factor(centPlotdf11_13$node, levels = rev(node_order_full))
centPlotdf11_13 <- centPlotdf11_13[order(centPlotdf11_13$measure,
                                         centPlotdf11_13$node), ]

ggplot(centPlotdf11_13, aes(x = value, y = node)) +
  geom_path(aes(linetype = measure, group = measure),
            lineend = "butt", linejoin = "round") +
  geom_point(aes(fill = Domain), shape = 21, size = 3, stroke = 0.6) +
  scale_fill_manual(
    name   = "Domain",
    values = c("Functional Disability" = "#E69F00",
               "Depression"            = "#56B4E9")
  ) +
  scale_linetype_manual(
    name   = "Centrality Measure",
    values = c("Out-Expected Influence" = 1,
               "In-Expected Influence"  = 2)
  ) +
  guides(
    linetype = guide_legend(order = 1),
    fill     = guide_legend(order = 2)
  ) +
  labs(
    x = "Cross-Lagged Centrality (z-scored)",
    y = "Nodes"
  ) +
  theme_bw() +
  theme(
    panel.grid.minor = element_blank(),
    axis.text.y = element_text(size = 11, color = "black"),
    axis.text.x = element_text(size = 11, color = "black"),
    axis.title  = element_text(size = 13, face = "bold"),
    legend.position = "right",
    legend.text  = element_text(size = 10),
    legend.title = element_text(size = 12, face = "bold")
  )
dev.off()


# ------------------------------------------------------------
# 5️⃣ Bootstrapped Edge CI
# ------------------------------------------------------------
pdf(file.path(out_dir, "Bootstrap_EdgeCI_2011_2013.pdf"), width = 8, height = 6)
plot(Boot11_13, order="sample", labels=F, legend=F, meanColor=NA) + 
  xlab("Edge Weight") +
  theme(plot.title=element_text(hjust=0.5, size=12, face="bold"),
        strip.text=element_blank(),
        axis.text.x=element_text(size=8))
dev.off()

# ------------------------------------------------------------
# 6️⃣ Bootstrap centrality stability (case-drop)
# ------------------------------------------------------------
pdf(file.path(out_dir, "Bootstrap_Stability_2011_2013.pdf"), width = 8, height = 6)
plot(caseBoot11_13, statistics=c("outExpectedInfluence","inExpectedInfluence"))
dev.off()

# ------------------------------------------------------------
# 7️⃣ Difference test plots (edges and centrality)
# ------------------------------------------------------------
pdf(file.path(out_dir, "DifferenceTests_2011_2013.pdf"), width = 8, height = 6)
edgeDiffTest11_13
plot(Boot11_13, "outExpectedInfluence", plot="difference", order="sample")
plot(Boot11_13, "inExpectedInfluence", plot="difference", order="sample")
dev.off()
# ------------------------------------------------------------
pdf(file.path(out_dir, "edge_2011_2013.pdf"), width = 8, height = 6)
edgeDiffTest11_13
plot(Boot11_13, "edge", plot = "difference", order = "sample",
     onlyNonZero = TRUE)
dev.off()

