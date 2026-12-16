library(ggplot2)
library(MASS)
library(brms)
#install.packages("ggExtra")
library(ggExtra)
#install.packages("rJava")
library(rJava)
library(scatteR)
#install.packages("scagnostics")
library(scagnostics)


############## Base functions ############## 
# Set a seed for reproducibility
set.seed(123) 

Dir <- getwd()

NormalizeData <- function(x, y){
  # Center
  x <- x - mean(x)
  y <- y - mean(y)
  
  # Shared scaling factor preserves shape
  max_abs <- max(abs(c(x, y)))
  
  x <- x / max_abs * 0.9
  y <- y / max_abs * 0.9
  
  df <- data.frame(x,y)
  
  return(df)
}


DataPlotter <- function(df){
  # visualize scatterplot - neutral
  simple_plot <- ggplot(df, aes(x, y))+
    geom_point(alpha = 0.9) +
    theme(panel.border = element_rect(colour = "black"),
          panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          panel.background = element_blank(),
          axis.ticks.x=element_blank(),
          axis.text.x=element_blank(),
          axis.ticks.y=element_blank(),
          axis.text.y=element_blank())  +   
    labs(x = "X",
         y = "Y")
  
  return(simple_plot)
}



############## Bivariate normal scatterplot ############## 


GenScatter <- function(n_points, variance, correlation){
  
  # calc covariance
  covariance <- correlation * sqrt(variance) * sqrt(variance)
  
  # generate data
  bvnData <- mvrnorm(
    n = n_points, 
    mu = c(0, 0), 
    Sigma = matrix(c(variance, covariance, covariance, variance), 
                   ncol = 2)
  )

  # create df
  bvnData <- as.data.frame(bvnData)
  df <- NormalizeData(bvnData$V1, bvnData$V2)
  
  return(df)
}

# set parameters
n <- 400
r <- -0.9
v <- 0.8

df <- GenScatter(n, v, r)
scagnostics(df)
DataPlotter(df)

for (i in 1:5){
  #n <- i * 200
  #v <- i * 0.2 
  #r <- i * 0.2
  
  DF <- GenScatter(n, v, r)
  v_str <- gsub("\\.", "", as.character(v))
  r_str <- gsub("\\.", "", as.character(r))
  file_name <- paste0(Dir, "/data/scatter_", n, "_v", v_str, "_rneg", r_str, "_i", i, ".csv")
  #write.csv(DF, file_name, row.names = FALSE)
  
  print(scagnostics(DF))
  print(DataPlotter(DF))
}



############## 2 cluster scatterplot ############## 


GenScatter <- function(n_points, set_sd, set_m1, set_m2){
  
  n_clusters <- 2
  
  # data
  x <- rnorm(n_points/n_clusters, mean = set_m1, sd = set_sd)
  y <- rnorm(n_points/n_clusters, mean = set_m1, sd = set_sd)
  df1 <- NormalizeData(x, y)
  
  x <- rnorm(n_points/n_clusters, mean = set_m2, sd = set_sd)
  y <- rnorm(n_points/n_clusters, mean = set_m2, sd = set_sd)
  df2 <- NormalizeData(x, y)
  
  clusterData <- rbind(df1, df2)
  
  return(clusterData)
}

n_p <- 800
sd <- 0.01
m1 <- 0
m2 <- 4

DF <- GenScatter(n_p, sd, m1, m2)
DataPlotter(DF)


for (i in 1:5){

  DF <- GenScatter(n_p, sd, m1, m2)
  sd_str <- gsub("\\.", "", as.character(sd))
  file_name <- paste0(Dir, "/data/twocluster_", n_p, "_sd", sd_str, "_i", i, ".csv")
  #write.csv(DF, file_name, row.names = FALSE)
  
  print(scagnostics(DF))
  print(DataPlotter(DF))
  
  }



############## 3 cluster scatterplot ############## 

GenScatter <- function(n_points, set_sd, set_m1, set_m2){
  n_clusters <- 3
  
  # data
  x <- rnorm(n_points/n_clusters, mean = set_m1, sd = set_sd)
  y <- rnorm(n_points/n_clusters, mean = set_m1, sd = set_sd)
  df1 <- NormalizeData(x, y)
  
  x <- rnorm(n_points/n_clusters, mean = set_m1, sd = set_sd)
  y <- rnorm(n_points/n_clusters, mean = set_m2, sd = set_sd)
  df2 <- NormalizeData(x, y)
  
  x <- rnorm(n_points/n_clusters, mean = set_m2, sd = set_sd)
  y <- rnorm(n_points/n_clusters, mean = set_m2, sd = set_sd)
  df3 <- NormalizeData(x, y)
  
  clusterData <- rbind(df1, df2, df3)
  
  # visualize scatterplot - neutral
  simple_plot <- ggplot(clusterData, aes(x, y))+
    geom_point(alpha = 0.9) +
    theme(panel.border = element_rect(colour = "black"),
          panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          panel.background = element_blank(),
          axis.ticks.x=element_blank(),
          axis.text.x=element_blank(),
          axis.ticks.y=element_blank(),
          axis.text.y=element_blank())  + 
    labs(x = "X",
         y = "Y")
  
  return(simple_plot)
  #return(clusterData)
}

n_p <- 800
sd <- 0.8
m1 <- 0
m2 <- 4

for (i in 1:2){
  #print(GenScatter(n_p, sd, m1, m2))
  DF <- GenScatter(n_p, sd, m1, m2)
  sd_str <- gsub("\\.", "", as.character(sd))
  file_name <- paste0(Dir, "/data/threecluster_", n_p, "_sd", sd_str, "_i", i, ".csv")
  #write.csv(DF, file_name, row.names = FALSE)
  print(DF)
}




############## 4 cluster scatterplot ############## 

GenScatter <- function(n_points, set_sd, set_m1, set_m2){
  n_clusters <- 4
  
  # data
  x <- rnorm(n_points/n_clusters, mean = set_m1, sd = set_sd)
  y <- rnorm(n_points/n_clusters, mean = set_m1, sd = set_sd)
  df1 <- NormalizeData(x, y)
  
  x <- rnorm(n_points/n_clusters, mean = set_m1, sd = set_sd)
  y <- rnorm(n_points/n_clusters, mean = set_m2, sd = set_sd)
  df2 <- NormalizeData(x, y)
  
  x <- rnorm(n_points/n_clusters, mean = set_m2, sd = set_sd)
  y <- rnorm(n_points/n_clusters, mean = set_m2, sd = set_sd)
  df3 <- NormalizeData(x, y)
  
  x <- rnorm(n_points/n_clusters, mean = set_m2, sd = set_sd)
  y <- rnorm(n_points/n_clusters, mean = set_m1, sd = set_sd)
  df4 <- NormalizeData(x, y)
  
  
  clusterData <- rbind(df1, df2, df3, df4)
  
  # visualize scatterplot - neutral
  simple_plot <- ggplot(clusterData, aes(x, y))+
    geom_point(alpha = 0.9) +
    theme(panel.border = element_rect(colour = "black"),
          panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          panel.background = element_blank(),
          axis.ticks.x=element_blank(),
          axis.text.x=element_blank(),
          axis.ticks.y=element_blank(),
          axis.text.y=element_blank())  +
    labs(x = "X",
         y = "Y")
  
  #return(simple_plot)
  return(clusterData)
}


n_p <- 800
sd <- 0.8
m1 <- 0
m2 <- 4

print(GenScatter(n_p, sd, m1, m2))

for (i in 1:2){
  DF <- GenScatter(n_p, sd, m1, m2)
  sd_str <- gsub("\\.", "", as.character(sd))
  file_name <- paste0(Dir, "/data/fourcluster_", n_p, "_sd", sd_str, "_i", i, ".csv")
  write.csv(DF, file_name, row.names = FALSE)
  }



############## two cluster normal scatterplot ############## 

GenScatter <- function(n_points, Sigma, mu2){
  # cluster 1
  cluster1 <- mvrnorm(
    n = n_points*0.5,
    mu = c(0, 0),
    Sigma = Sigma,
    empirical = TRUE
  )
  
  # cluster 2
  cluster2 <- mvrnorm(
    n = n_points*0.5,
    mu = mu2,
    Sigma = Sigma,
    empirical = TRUE
  )
  
  # combine
  bvnData <- rbind(cluster1, cluster2) |>
    as.data.frame()
  
  print(cor(cluster1))
  print(cor(cluster2))
  print(cor(bvnData$V1, bvnData$V2))
  
  # plot
  plot <- ggplot(bvnData, aes(V1, V2)) +
    theme(
      panel.border = element_rect(colour = "black", fill = NA),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      panel.background = element_blank(),
      axis.ticks.x = element_blank(),
      axis.text.x = element_blank(),
      axis.ticks.y = element_blank(),
      axis.text.y = element_blank()
    ) +
    labs(x = "X", y = "Y") 
  
  return(plot)
}


# parameters
n_points <- 300
# correlation of 0.6 for each cluster
Sigma6 <- matrix(c(0.3, 0.18, 0.18, 0.3), ncol = 2)
# correlation of 0.4 for each cluster
Sigma4 <- matrix(c(0.3, 0.12, 0.12, 0.3), ncol = 2)

mu2.1 <- c(1.5, 1.5)  # overlapping
mu2.2 <- c(2, 2)      # little separation
mu2.3 <- c(3, 3)      # moderately separated
mu2.4 <- c(4, 4)      # clearly separated


print(GenScatter(n_points, Sigma4, mu2.3) + geom_point(alpha = 1))


for (i in 1:4){
  temp_plot <- GenScatter(n_points, Sigma4, mu2.1)
  # simple
  print(temp_plot + geom_point(alpha = 1))
  # regression 95 CI band
  print(temp_plot + geom_point(alpha = 1) + 
          stat_smooth(method = "lm",
                      formula = y ~ x,
                      geom = "smooth",
                      se = TRUE,
                      level = .95,
                      color = NA))
  # smoothend
  #print(temp_plot +
  #        stat_density_2d(geom = "tile", aes(fill = after_stat(density)), contour = FALSE) +
  #        scale_fill_viridis_c() +
  #        geom_point(alpha = 1, color = "white") +
  #        guides(fill = "none") )
  # contours 
  print(temp_plot +
          #geom_density_2d() +
          geom_point() )
  # elipse
  #print(temp_plot +
  #        stat_ellipse(geom = "polygon", alpha = 0.15, level = 0.95, type = "norm") +
  #        geom_point(alpha = 1) )
  #
}





############## Bivariate exponential ############## 

GenExpScatter <- function(n_points, r){
  
  # generate data
  x <- rexp(n_points*0.5, rate = r)
  y <- rexp(n_points*0.5, rate = r)
  
  # create df
  Data <- data.frame(x,y)
  
  # visualize scatterplot
  simple_plot <- ggplot(Data, aes(x, y))+
    geom_point(alpha = 0.9) +
    theme(panel.border = element_rect(colour = "black"),
          panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          panel.background = element_blank(),
          axis.ticks.x=element_blank(),
          axis.text.x=element_blank(),
          axis.ticks.y=element_blank(),
          axis.text.y=element_blank())  +
    labs(x = "X",
         y = "Y")
  
  return(simple_plot)
}

# set parameters
n_points <- 400
rate <- 0.1

for (i in 1:5){
  rate <- i*20
  # calc covariance
  #cov <- r * sqrt(v) * sqrt(v)
  print(rate)
  
  print(GenExpScatter(n_points, rate))
}



############## Bivariate lognormal ############## 

GenScatter <- function(n_points, ml, sdl){
  
  # generate data
  x <- rlnorm(n_points, meanlog = ml, sdlog = sdl)
  y <- rlnorm(n_points, meanlog = ml, sdlog = sdl)
  # dlnorm, plnorm, qlnorm, rlnorm

  # create df
  Data <- NormalizeData(x, y)
  
  # visualize scatterplot
  simple_plot <- ggplot(Data, aes(x, y))+
    geom_point(alpha = 0.9) +
    theme(panel.border = element_rect(colour = "black"),
          panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          panel.background = element_blank(),
          axis.ticks.x=element_blank(),
          axis.text.x=element_blank(),
          axis.ticks.y=element_blank(),
          axis.text.y=element_blank()) +
    labs(x = "X",
         y = "Y")
  
  #return(simple_plot)
  return(Data)
}

# set parameters
n_points <- 400
mlog <- 0
sdlog <- 0.5

print(GenScatter(n_points, mlog, sdlog))

for (i in 1:2){
  DF <- GenScatter(n_points, mlog, sdlog)
  sd_str <- gsub("\\.", "", as.character(sdlog))
  file_name <- paste0(Dir, "/data/log_", n_points, "sd_log_", sd_str, "_i", i, ".csv")
  write.csv(DF, file_name, row.names = FALSE)
}



############## Bivariate gamma ############## 

GenScatter <- function(n_points, s, r){
  # generate data points
  x <- rgamma(n_points, shape = s, rate = r)
  y <- rgamma(n_points, shape = s, rate = r)
  
  # create df
  df <- data.frame(x,y)
  
  # visualize scatterplot
  simple_plot <- ggplot(df, aes(x, y))+
    geom_point(alpha = 0.9) +
    theme(panel.border = element_rect(colour = "black"),
          panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          panel.background = element_blank(),
          axis.ticks.x=element_blank(),
          axis.text.x=element_blank(),
          axis.ticks.y=element_blank(),
          axis.text.y=element_blank())  +
    labs(x = "X",
         y = "Y")
}

n_points <- 400
shape <- 2
rate <- 10

for (i in 1:5){
  #n_points <- i * 100
  #shape <- i 
  rate <- i *0.5
  print(rate)
    
  print(GenScatter(n_points, shape, rate))
}



############## Bivariate beta ############## 

GenScatter <- function(n_points, s1, s2, n){
  # generate data
  x <- rbeta(n_points, shape1 = s1, shape2 = s2, ncp = n)
  y <- rbeta(n_points, shape1 = s1, shape2 = s2, ncp = n)
  
  #plot(y)
  
  # create df
  Data <- data.frame(x,y)
  
  # visualize scatterplot
  simple_plot <- ggplot(Data, aes(x, y))+
    geom_point(alpha = 0.9) +
    theme(panel.border = element_rect(colour = "black"),
          panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          panel.background = element_blank(),
          axis.ticks.x=element_blank(),
          axis.text.x=element_blank(),
          axis.ticks.y=element_blank(),
          axis.text.y=element_blank()) +
    labs(x = "X",
         y = "Y")
  
  return(simple_plot)
}

n <- 400
s1 <- 0.5
s2 <- 1
ncp <- 0

for (i in 1:5){
  n <- i * 100
  #s1 <- i * 0.2
  #s2 <- i * 0.2
  #ncp <- i * 2
  
  #print(ncp)
  
  print(GenScatter(n, s1, s2, ncp))
}


############## Bivariate uniform ############## 

GenScatter <- function(n_points){
  # generate data
  x <- runif(n_points, 0, 1)
  y <- runif(n_points, 0, 1)
  
  # create df
  Data <- data.frame(x,y)
  
  # visualize scatterplot
  simple_plot <- ggplot(Data, aes(x, y))+
    geom_point(alpha = 0.9) +
    theme(panel.border = element_rect(colour = "black"),
          panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          panel.background = element_blank(),
          axis.ticks.x=element_blank(),
          axis.text.x=element_blank(),
          axis.ticks.y=element_blank(),
          axis.text.y=element_blank()) +
    labs(x = "X",
         y = "Y")
  
  #return(simple_plot)
  return(Data)
}

# set parameters
n_points <- 800

for (i in 1:16){
  n_points <- i *50
  #print(GenScatter(n_points))
  
  DF <- GenScatter(n_points)
  sd_str <- gsub("\\.", "", as.character(sd))
  file_name <- paste0(Dir, "/data/uniform_", n_points, "_i2", ".csv")
  write.csv(DF, file_name, row.names = FALSE)
}




############## Bivariate pareto ############## 

GenExpScatter <- function(n_points, l, s){
  # generate data
  x <- rpareto(n_points, location = l, shape = s)
  y <- rpareto(n_points, location = l, shape = s)
  
  # create df
  Data <- data.frame(x,y)
  
  # visualize scatterplot
  simple_plot <- ggplot(Data, aes(x, y))+
    geom_point(alpha = 0.9) +
    theme(panel.border = element_rect(colour = "black"),
          panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          panel.background = element_blank(),
          axis.ticks.x=element_blank(),
          axis.text.x=element_blank(),
          axis.ticks.y=element_blank(),
          axis.text.y=element_blank())  +
    labs(x = "X",
         y = "Y")
}

n <- 400
l <- 5
s <- 0.5

for (i in 1:5){
  n <- i * 100
  #l <- i * 2 -1
  #s <- i *0.2 - 0.1

  print(l)
  
  print(GenScatter(n, l, s))
}




############## summ stats visualizations ###########

# regression line
ggplot(bvnData, aes(V1, V2))+
  geom_point(alpha = 0.9) +
  theme(panel.border = element_rect(colour = "black"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.y=element_blank(),
        axis.text.y=element_blank()) +
  labs(x = "X",
       y = "Y") +                                     
  stat_smooth(method = "lm",
              formula = y ~ x,
              geom = "smooth",
              se = FALSE)

# regression line + 95 CI band
ggplot(bvnData, aes(V1, V2))+
  geom_point(alpha = 0.9) +
  theme(panel.border = element_rect(colour = "black"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.y=element_blank(),
        axis.text.y=element_blank()) +
  labs(x = "X",
       y = "Y") +                                     
  stat_smooth(method = "lm",
              formula = y ~ x,
              geom = "smooth",
              se = TRUE,
              level = .95)

# regression 95 CI band
ggplot(bvnData, aes(V1, V2))+
  geom_point(alpha = 0.9) +
  theme(panel.border = element_rect(colour = "black"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.y=element_blank(),
        axis.text.y=element_blank()) +
  labs(x = "X",
       y = "Y") +
  stat_smooth(method = "lm",
              formula = y ~ x,
              geom = "smooth",
              se = TRUE,
              level = .95,
              color = NA)

# heatmap
ggplot(bvnData, aes(V1, V2)) +
  geom_density_2d_filled() +
  geom_point(color = "white") +
  theme(panel.border = element_rect(colour = "black"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.y=element_blank(),
        axis.text.y=element_blank()) +
  labs(x = "X",
       y = "Y")

ggplot(bvnData, aes(V1, V2)) +
  geom_density_2d() +
  geom_point(alpha = 1) +
  theme(panel.border = element_rect(colour = "black"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.y=element_blank(),
        axis.text.y=element_blank()) +
  labs(x = "X",
       y = "Y")

ggplot(bvnData, aes(V1, V2)) +
  stat_density_2d(geom = "tile", aes(fill = after_stat(density)), contour = FALSE) +
  scale_fill_viridis_c() +
  geom_point(alpha = 1, color = "white") +
  theme(panel.border = element_rect(colour = "black"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.y=element_blank(),
        axis.text.y=element_blank()) +
  labs(x = "X",
       y = "Y")


# CI ellipse (levels from https://projecteuclid.org/journalArticle/Download?urlId=10.1214%2F12-STS402)
ggplot(bvnData, aes(V1, V2)) +
  stat_ellipse(geom = "polygon", alpha = 0.15, level = 0.95, type = "norm") +
  stat_ellipse(geom = "polygon", alpha = 0.15, level = 0.68, type = "norm") +
  stat_ellipse(geom = "polygon", alpha = 0.15, level = 0.40, type = "norm") +
  geom_point(alpha = 1) +
  theme(panel.border = element_rect(colour = "black"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(colour = "black"),
        panel.background = element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.y=element_blank(),
        axis.text.y=element_blank()) +
  labs(x = "X",
       y = "Y")

ggplot(bvnData, aes(V1, V2)) +
  stat_ellipse(geom = "polygon", alpha = 0.15, level = 0.95, type = "norm") +
  geom_point(alpha = 1) +
  theme(panel.border = element_rect(colour = "black"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(colour = "black"),
        panel.background = element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.y=element_blank(),
        axis.text.y=element_blank()) +
  labs(x = "X",
       y = "Y")

ggplot(bvnData, aes(V1, V2)) +
  stat_ellipse(level = 0.95, type = "norm") +
  geom_point(alpha = 1) +
  theme(panel.border = element_rect(colour = "black"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(colour = "black"),
        panel.background = element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.y=element_blank(),
        axis.text.y=element_blank()) +
  labs(x = "X",
       y = "Y")


# marginal plots
scatter <- ggplot(bvnData, aes(V1, V2)) +
  geom_point(alpha = 1) +
  theme(panel.border =  element_rect(colour = "black"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.y=element_blank(),
        axis.text.y=element_blank()) +
  labs(x = "X",
       y = "Y")

ggMarginal(scatter,  type="boxplot")
ggMarginal(scatter, type="density")
ggMarginal(scatter, type="histogram")



############## calculate outliers ###########

# IQR outlier - point_size
iqr_size <- boxplot.stats(bvnData$point_size)$out   #IQR
Q1 <- quantile(iqr_size, probs=c(.25))
Q3 <- quantile(iqr_size, probs=c(.75))
upper_iqr <- Q3 + (1.5 * iqr_size)
lower_iqr <- Q1 - (1.5 * iqr_size)
bvnData$iqr_out_size <- bvnData$point_size < lower_iqr | bvnData$point_size > upper_iqr

ggplot(bvnData, aes(V1, V2, color=iqr_out_size))+
  geom_point(size=point_size) +
  theme(panel.border = element_blank(),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(colour = "black"),
        panel.background = element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.y=element_blank(),
        axis.text.y=element_blank()) +
  labs(x = NULL,
       y = NULL,
       title = "IQR outlier - size",
       color="outlier")

# MAD outlier - point size
lower_bound <- median(bvnData$point_size) - 3 * mad(bvnData$point_size, constant = 1) # Hampel filter (MAD)
upper_bound <- median(bvnData$point_size) + 3 * mad(bvnData$point_size, constant = 1)
bvnData$mad_out_size <- bvnData$point_size < lower_bound | bvnData$point_size > upper_bound

ggplot(bvnData, aes(V1, V2, color=mad_out_size))+
  geom_point(size=point_size) +
  theme(panel.border = element_blank(),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(colour = "black"),
        panel.background = element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.y=element_blank(),
        axis.text.y=element_blank()) +
  labs(x = NULL,
       y = NULL,
       title = "MAD outlier - size",
       color="outlier")

# z score outlier - point size
z_point_size <- scale(bvnData$point_size)  # Z score
bvnData$z_out_size <-  z_point_size < -3 | z_point_size > 3   # < -3 or > 3 is considered as extremely rare

ggplot(bvnData, aes(V1, V2, color=z_out_size))+
  geom_point(size=point_size) +
  theme(panel.border = element_blank(),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(colour = "black"),
        panel.background = element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.y=element_blank(),
        axis.text.y=element_blank()) +
  labs(x = NULL,
       y = NULL,
       title = "Z outlier - size",
       color="outlier")



# IQR outlier - color
iqr_color <- boxplot.stats(bvnData$point_color)$out  #IQR
Q1 <- quantile(iqr_color, probs=c(.25))
Q3 <- quantile(iqr_color, probs=c(.75))
upper_iqr <- Q3 + (1.5 * iqr_color)
lower_iqr <- Q1 - (1.5 * iqr_color)
bvnData$iqr_out_color <- bvnData$point_color < lower_iqr | bvnData$point_color > upper_iqr

ggplot(bvnData, aes(V1, V2, color=iqr_out_color))+
  geom_point() +
  theme(panel.border = element_blank(),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(colour = "black"),
        panel.background = element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.y=element_blank(),
        axis.text.y=element_blank()) +
  labs(x = NULL,
       y = NULL,
       title = "IQR outlier - color",
       color="outlier")

# z-score outlier - color
z_point_color <- scale(bvnData$point_color)  # Z score
summary(z_point_color)
bvnData$z_out_color <- z_point_color < -3 | z_point_color > 3   # < -3 or > 3 is considered as extremely rare

ggplot(bvnData, aes(V1, V2, color=z_out_color))+
  geom_point() +
  theme(panel.border = element_blank(),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(colour = "black"),
        panel.background = element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.y=element_blank(),
        axis.text.y=element_blank()) +
  labs(x = NULL,
       y = NULL,
       title = "z-scored outlier - color",
       color="outlier")

# MAD outlier - color
lower_bound <- median(bvnData$point_color) - 3 * mad(bvnData$point_color, constant = 1) # Hampel filter (MAD)
upper_bound <- median(bvnData$point_color) + 3 * mad(bvnData$point_color, constant = 1)
bvnData$mad_out_color <- bvnData$point_color < lower_bound | bvnData$point_color > upper_bound

ggplot(bvnData, aes(V1, V2, color=mad_out_color))+
  geom_point() +
  theme(panel.border = element_blank(),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(colour = "black"),
        panel.background = element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.y=element_blank(),
        axis.text.y=element_blank()) +
  labs(x = NULL,
       y = NULL,
       title = "MAD outlier - color",
       color="outlier")



# positional outlier BVN
df <- subset(bvnData, select = c(V1, V2))
df$md <- mahalanobis(df, colMeans(df), cov(df))
df$md_p <- pchisq(df$md, df=1, lower.tail=FALSE)
bvnData$md_out <- ifelse(df$md_p<0.001, TRUE, FALSE)

# scatter with MD outlier
ggplot(bvnData, aes(V1, V2, color=md_out))+
  geom_point() +
  #stat_smooth(aes(group = 1), method = "lm", formula = y ~ x, color="black") +
  theme(panel.border = element_blank(),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(colour = "black"),
        panel.background = element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.y=element_blank(),
        axis.text.y=element_blank()) +
  labs(x = NULL,
       y = NULL,
       title = "mahalanobis distance outlier (positional)",
       color="outlier")






########## Iris dataset ########

iris

# Petal.Length X Petal.Width
iris_plot <- ggplot(iris, aes(Petal.Length, Petal.Width)) +
  theme(panel.border = element_blank(),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(colour = "black"),
        panel.background = element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.y=element_blank(),
        axis.text.y=element_blank()) 

# scatter simple
iris_plot + geom_point()

# regression 95 CI band
iris_plot + 
  geom_point() +
  stat_smooth(method = "lm",
              formula = y ~ x,
              geom = "smooth",
              se = TRUE,
              level = .95,
              color = NA)

# elipse
iris_plot +
  stat_ellipse(geom = "polygon", alpha = 0.15, level = 0.95, type = "norm") +
  geom_point(alpha = 1) 


# heatmap
iris_plot + 
  geom_density_2d_filled() +
  #scale_fill_manual(values = colorRampPalette(c("#c9c8c5", "#fee890"))(12))+
  geom_point(color = "white") +
  guides(fill = "none")

# smoothend
iris_plot +
        stat_density_2d(geom = "tile", aes(fill = after_stat(density)), contour = FALSE) +
        scale_fill_viridis_c() +
        geom_point(alpha = 1, color = "white") +
        guides(fill = "none") +
  guides(fill = "none")

# contours  
iris_plot +
  geom_density_2d() +
  geom_point() 



# Petal.Length X Petal.Width include species
iris_plot2 <- ggplot(iris, aes(Petal.Length, Petal.Width, color = Species)) +
  theme(panel.border = element_blank(),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(colour = "black"),
        panel.background = element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.y=element_blank(),
        axis.text.y=element_blank()) 

# scatter simple
iris_plot2 + geom_point()

# regression 95 CI band
iris_plot2 + 
  geom_point() +
  stat_smooth(method = "lm",
              fullrange=FALSE,
              se = TRUE,
              level = .95)

# elipse
iris_plot2 +
  stat_ellipse(geom = "polygon", alpha = 0.15, level = 0.95, type = "norm") +
  geom_point(alpha = 1) 




########## Simpson's Paradox ########
# https://easystats.github.io/bayestestR/reference/simulate_simpson.html

sim_data <- simulate_simpson(
  n = 100,
  r = -0.5,
  groups = 3,
  difference = 1.6,
  group_prefix = "G_"
)

plot <- ggplot(sim_data, aes(V1, V2)) +
  theme(panel.border = element_blank(),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(colour = "black"),
        panel.background = element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.y=element_blank(),
        axis.text.y=element_blank()) 

plot + geom_point()

# regression 95 CI band
plot + 
  geom_point() +
  stat_smooth(method = "lm",
              formula = y ~ x,
              geom = "smooth",
              se = TRUE,
              level = .95,
              color = NA)

# heatmap
plot + 
  geom_density_2d_filled() +
  geom_point(color = "white") +
  guides(fill = "none")

# smoothend
plot +
  stat_density_2d(geom = "tile", aes(fill = after_stat(density)), contour = FALSE) +
  scale_fill_viridis_c() +
  geom_point(alpha = 1, color = "white") +
  guides(fill = "none") +
  guides(fill = "none")

# contours  
plot +
  geom_density_2d() +
  geom_point() 

plot +
  stat_ellipse(geom = "polygon", alpha = 0.15, level = 0.95, type = "norm") +
  geom_point()

# grouped plot
grouped_plot <- ggplot(sim_data, aes(V1, V2, color= Group)) +
  scale_color_manual(values = c(G_1 = "black", G_2 = "black", G_3 = "black"))+
  theme(panel.border = element_blank(),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.line = element_line(colour = "black"),
        panel.background = element_blank(),
        axis.ticks.x=element_blank(),
        axis.text.x=element_blank(),
        axis.ticks.y=element_blank(),
        axis.text.y=element_blank()) 

grouped_plot + geom_point()

# regression 95 CI band
grouped_plot + 
  geom_point() +
  stat_smooth(method = "lm",
              fullrange=FALSE,
              se = TRUE,
              level = .95)

# elipse
grouped_plot +
  stat_ellipse(geom = "polygon", alpha = 0.15, level = 0.95, type = "norm") +
  geom_point(alpha = 1) 






########## non linear functions ########## 

# heteroscedastic relationship - exponential
GenHeteroExp <- function(n_points, sd_mod, exp_mod){
  
  x <- rbeta(n, shape1 = 2, shape2 = 5)
  y <- exp(exp_mod*x) + rnorm(n_points, mean = 0, sd = x*sd_mod)
  
  Data <- NormalizeData(x, y)
  
  # visualize scatterplot
  simple_plot <- ggplot(Data, aes(x, y))+
    geom_point(alpha = 0.9) +
    theme(panel.border = element_rect(colour = "black"),
          panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          panel.background = element_blank(),
          axis.ticks.x=element_blank(),
          axis.text.x=element_blank(),
          axis.ticks.y=element_blank(),
          axis.text.y=element_blank()) +
    labs(x = "X",
         y = "Y")
  
  #return(simple_plot)
  return(Data)
}

n <- 400
sd_mod <- 1
exp_mod <- 3

print(GenHeteroExp(n, sd_mod, exp_mod))

for (i in 1:2) {
  DF <- GenHeteroExp(n, sd_mod, exp_mod)
  sd_str <- gsub("\\.", "", as.character(sd_mod))
  file_name <- paste0(Dir, "/data/hlog_", n, "sd_mod_", sd_str, "_i", i, ".csv")
  write.csv(DF, file_name, row.names = FALSE)
}



# heteroscedastic relationship - linear
GenHeteroLin <- function(n_points, sd_mod, lin_mod){
  x <- rbeta(n_points, shape1 = 2, shape2 = 5)
  y <- lin_mod*x + rnorm(n_points, mean = 0, sd = x * sd_mod)
  
  df <- NormalizeData(x, y)
  
  # visualize scatterplot
  simple_plot <- ggplot(df, aes(x, y))+
    geom_point(alpha = 0.9) +
    theme(panel.border = element_rect(colour = "black"),
          panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          panel.background = element_blank(),
          axis.ticks.x=element_blank(),
          axis.text.x=element_blank(),
          axis.ticks.y=element_blank(),
          axis.text.y=element_blank()) +
    labs(x = "X",
         y = "Y")
  
  #return(simple_plot)
  return(df)
}

lin_mod <- 2
sd_mod <- 0.3
n <- 400

print(GenHeteroLin(n, sd_mod, lin_mod))

for (i in 1:2) {
  DF <- GenHeteroLin(n, sd_mod, exp_mod)
  sd_str <- gsub("\\.", "", as.character(sd_mod))
  file_name <- paste0(Dir, "/data/hlinear_", n, "sd_mod_", sd_str, "_i", i, ".csv")
  write.csv(DF, file_name, row.names = FALSE)
}

# quadratic
GenQuadratic <- function(n_points, s, a){

  x <- runif(n_points, -1, 1)
  y <- a*x^2 + rnorm(n_points, mean = 0, sd = s)
  
  # create df
  Data <- data.frame(x,y)
  
  # visualize scatterplot
  simple_plot <- ggplot(Data, aes(x, y))+
    geom_point(alpha = 0.9) +
    theme(panel.border = element_rect(colour = "black"),
          panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          panel.background = element_blank(),
          axis.ticks.x=element_blank(),
          axis.text.x=element_blank(),
          axis.ticks.y=element_blank(),
          axis.text.y=element_blank()) +
    labs(x = "X",
         y = "Y")
  
  #return(simple_plot) 
  return(Data)
}

n <- 400
sd <- 0.05
a <- 1

print(GenQuadratic(n, sd, a))

for (i in 1:2) {
  DF <- GenQuadratic(n, sd, a)
  sd_str <- gsub("\\.", "", as.character(sd))
  file_name <- paste0(Dir, "/data/quad_", n, "_sd", sd_str, "_i", i, ".csv")
  write.csv(DF, file_name, row.names = FALSE)
}



# log rhythmic
GenLogrhythmic <- function(n_points, s, e){
  
  x <- runif(n_points, 0, 5)
  y <- exp(e * x) + rnorm(n_points, mean = 0, sd = s)
  
  # create df
  Data <- data.frame(x,y)
  
  # visualize scatterplot
  simple_plot <- ggplot(Data, aes(x, y))+
    geom_point(alpha = 0.9) +
    theme(panel.border = element_rect(colour = "black"),
          panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          panel.background = element_blank(),
          axis.ticks.x=element_blank(),
          axis.text.x=element_blank(),
          axis.ticks.y=element_blank(),
          axis.text.y=element_blank()) +
    labs(x = "X",
         y = "Y")
  
  return(simple_plot) 
}


n <- 400
sd <- 1
exp <- 0.5

for (i in 1:5) {
  #n <- i *100
  exp <- i * 0.1 + 0.2
  print(exp)
  
  print(GenLogrhythmic(n, sd, exp))
}



# s- curve
GenScurve <- function(n_points, s, mod){
  
  x <- seq(-6, 6, length.out = n_points)
  y <- 1 / (1 + exp(mod*x)) + rnorm(n_points, mean = 0, sd = s)
  
  # create df
  Data <- data.frame(x,y)
  
  # visualize scatterplot
  simple_plot <- ggplot(Data, aes(x, y))+
    geom_point(alpha = 0.9) +
    theme(panel.border = element_rect(colour = "black"),
          panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          panel.background = element_blank(),
          axis.ticks.x=element_blank(),
          axis.text.x=element_blank(),
          axis.ticks.y=element_blank(),
          axis.text.y=element_blank()) +
    labs(x = "X",
         y = "Y")
  
  return(simple_plot) 
}


n <- 400
sd <- 0.07
exp_mod <- -1

for(i in 1:5){
  #n <- i * 100
  #sd <- i *0.02 + 0.01
  exp_mod <- i * -0.5
  print(exp_mod)
  
  print(GenScurve(n, sd, exp_mod))
}



# signoid
GenSignoid <- function(n_points, s, p, a){
  
  x <- seq(0, p*pi, length.out = n_points)
  y <- a * sin(x) + rnorm(n_points, 0, s)
  
  # create df
  Data <- data.frame(x,y)
  
  # visualize scatterplot
  simple_plot <- ggplot(Data, aes(x, y))+
    geom_point(alpha = 0.9) +
    theme(panel.border = element_rect(colour = "black"),
          panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          panel.background = element_blank(),
          axis.ticks.x=element_blank(),
          axis.text.x=element_blank(),
          axis.ticks.y=element_blank(),
          axis.text.y=element_blank()) +
    labs(x = "X",
         y = "Y")
  
  return(simple_plot)
}


n <- 300
sd <- 0.2
p <- 4
a <- 1

for (i in 1:5) {
  #n <- i *100
  #sd <- i * 0.1
  a <- i * 0.5

  print(GenSignoid(n, sd, p, a))
}


# : Nonlinear data with a specified correlation
GenScatter <- function(n, s, p){
  x <- rnorm(n)
  y <- p * x^3 + rnorm(n, 0, s)
  
  # create df
  Data <- data.frame(x,y)
  
  # visualize scatterplot
  simple_plot <- ggplot(Data, aes(x, y))+
    geom_point(alpha = 0.9) +
    theme(panel.border = element_rect(colour = "black"),
          panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          panel.background = element_blank(),
          axis.ticks.x=element_blank(),
          axis.text.x=element_blank(),
          axis.ticks.y=element_blank(),
          axis.text.y=element_blank()) +
    labs(x = "X",
         y = "Y")
  
  return(simple_plot)
}

n <- 400
s <- 3
p <- 3

for(i in 1:5){
  #s <- i * 2 -1
  n <- i * 100
  #p <- i * 0.5
  
  print(GenScatter(n, s, p))
}



# non linear bivariate normal, skewed
GenScatter <- function(n_points, cov){
  
  Sigma <- matrix(c(1, cov,
                    cov, 1), 2, 2)
  
  dat <- mvrnorm(n_points, mu = c(0, 0), Sigma = Sigma)
  
  x <- dat[, 1]
  y <- dat[, 2]^2
  
  # create df
  Data <- data.frame(x,y)
  
  # visualize scatterplot
  simple_plot <- ggplot(Data, aes(x, y))+
    geom_point(alpha = 0.9) +
    theme(panel.border = element_rect(colour = "black"),
          panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          panel.background = element_blank(),
          axis.ticks.x=element_blank(),
          axis.text.x=element_blank(),
          axis.ticks.y=element_blank(),
          axis.text.y=element_blank()) +
    labs(x = "X",
         y = "Y")
  
  return(simple_plot)
}


n <- 400
m <- 2
cov <- 0.7

for (i in 1:5) {
  #n <- i*100
  cov <- i *0.2 -0.4
  
  print(cov)
  
  print(GenScatter(n, cov))
}








