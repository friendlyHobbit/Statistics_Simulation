install.packages("scagnostics")
install.packages("ggExtra")
install.packages("rJava")
install.packages("scatteR")

library(ggplot2)
library(MASS)
library(brms)
library(ggExtra)
library(rJava)
library(scatteR)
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
n <- 800
r <- 0.5
v <- 0.2

df <- GenScatter(n, v, r)
scagnostics(df)
DataPlotter(df)



for (i in 1:9){
  r <- i * 0.1
  print(r)
  df <- GenScatter(800, 0.5, r)
  
  plotx <- ggplot(df, aes(x)) +
    geom_density() +
    ggtitle("x") +
    xlim(-1, 1) +
    ylim(0, 2)

  print(plotx)
}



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




############## calculate outliers ###########

# Mahalanobis outliers: Points that are unusually far from the center of the bivariate distribution.
MahalanobisOutliers <- function(df){

  # Calculate Mahalanobis distances
  D2 <- mahalanobis(
    df[, c("x", "y")],
    center = colMeans(df[, c("x", "y")]),
    cov = cov(df[, c("x", "y")])
  )
  # Define threshold
  threshold <- qchisq(0.975, df = 2)
  # Identify outliers
  df$outlier <- D2 > threshold
  
  return(df)
}

DF <- MahalanobisOutliers(GenScatter(n, v, r))

ggplot(DF, aes(x, y, color = outlier)) +
  geom_point() +
  theme_minimal()


# Regression residuals
RegResOutliers <- function(df){
  # Fit linear model
  model <- lm(y ~ x, data = df)
  # Calculate studentized residuals
  df$residual <- rstudent(model)
  # Identify potential outliers
  df$outlier <- abs(df$residual) > 2
  
  return(df)
}

DF <- RegResOutliers(GenScatter(n, v, r))

# Visualize
ggplot(DF, aes(x, y, color = outlier)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE) +
  theme_minimal()


# IQR outlier -  1.5×IQR rule
IQROutlier <- function(df){
  Q1_x <- quantile(df$x, probs=c(.25))
  Q3_x <- quantile(df$x, probs=c(.75))
  iqr_x <- Q3_x - Q1_x
  upper_iqr_x <- Q3_x + (1.5 * iqr_x)
  lower_iqr_x <- Q1_x - (1.5 * iqr_x)
  df$outlier_x <- df$x < lower_iqr_x | df$x > upper_iqr_x
  
  Q1_y <- quantile(df$y, probs=c(.25))
  Q3_y <- quantile(df$y, probs=c(.75))
  iqr_y <- Q3_y - Q1_y
  upper_iqr_y <- Q3_y + (1.5 * iqr_y)
  lower_iqr_y <- Q1_y - (1.5 * iqr_y)
  df$outlier_y <- df$y < lower_iqr_y | df$y > upper_iqr_y
  
  df$outlier <- df$outlier_x | df$outlier_y
  
  return(df)
}


DF <- IQROutlier(GenScatter(n, v, r))

# Visualize
ggplot(DF, aes(x, y, color = outlier)) +
  geom_point() +
  theme_minimal()




# MAD outlier
MADOutlier <- function(df){
  lower_bound_x <- median(df$x) - 3 * mad(df$x, constant = 1) # Hampel filter (MAD)
  upper_bound_x <- median(df$x) + 3 * mad(df$x, constant = 1)
  df$outlier_y <- df$x < lower_bound_x | df$x > upper_bound_x
  lower_bound_y <- median(df$y) - 3 * mad(df$y, constant = 1) # Hampel filter (MAD)
  upper_bound_y <- median(df$y) + 3 * mad(df$y, constant = 1)
  df$outlier_y <- df$y < lower_bound_y | df$y > upper_bound_y
  df$outlier <- df$outlier_y | df$outlier_y
  
  return(df)
}

df <- MADOutlier(GenScatter(n, v, r))

# Visualize
ggplot(df, aes(x, y, color = outlier)) +
  geom_point() +
  theme_minimal()


# cooks.distance - outlier is > 4/N
CooksDistOutlier <- function(df){
  fit = lm(x ~ y,data=df)
  co <- cooks.distance(fit)
  df$outlier <- co > (4/nrow(df))
  
  return(df)
}

df <- CooksDistOutlier(GenScatter(n, v, r))

# Visualize
ggplot(df, aes(x, y, color = outlier)) +
  geom_point() +
  theme_minimal()



############## test with kurtosis ############## 
#install.packages("gnorm")
library(gnorm)

# beta < 2: Higher kurtosis (heavier tails).
# beta = 2: Normal distribution (kurtosis = 3).
# beta > 2: Lower kurtosis (lighter tails).

x <- rgnorm(500, mu = 1, alpha = 1, beta = 3)
y <- rgnorm(500, mu = 1, alpha = 1, beta = 3)
df <- data.frame(x, y)

DataPlotter(df)

ggplot(df, aes(x)) +
  geom_density() + 
  ggtitle("x") 
#xlim(-1, 1) +
#ylim(0, 2)



############## 2 cluster scatterplot ############## 

GenScatter <- function(n_points, set_sd, set_m1, set_m2){
  
  n_clusters <- 2
  
  # data
  x <- rnorm(n_points/n_clusters, mean = set_m1, sd = set_sd)
  y <- rnorm(n_points/n_clusters, mean = set_m1, sd = set_sd)
  df1 <- data.frame(x, y)
  
  x <- rnorm(n_points/n_clusters, mean = set_m2, sd = set_sd)
  y <- rnorm(n_points/n_clusters, mean = set_m2, sd = set_sd)
  df2 <- data.frame(x, y)
  
  clusterData <- rbind(df1, df2)
  
  return(clusterData)
}

n_p <- 800
sd <- 1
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
  df1 <- data.frame(x, y)
  
  x <- rnorm(n_points/n_clusters, mean = set_m1, sd = set_sd)
  y <- rnorm(n_points/n_clusters, mean = set_m2, sd = set_sd)
  df2 <- data.frame(x, y)
  
  x <- rnorm(n_points/n_clusters, mean = set_m2, sd = set_sd)
  y <- rnorm(n_points/n_clusters, mean = set_m2, sd = set_sd)
  df3 <- data.frame(x, y)
  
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
  df1 <- data.frame(x, y)
  
  x <- rnorm(n_points/n_clusters, mean = set_m1, sd = set_sd)
  y <- rnorm(n_points/n_clusters, mean = set_m2, sd = set_sd)
  df2 <- data.frame(x, y)
  
  x <- rnorm(n_points/n_clusters, mean = set_m2, sd = set_sd)
  y <- rnorm(n_points/n_clusters, mean = set_m2, sd = set_sd)
  df3 <- data.frame(x, y)
  
  x <- rnorm(n_points/n_clusters, mean = set_m2, sd = set_sd)
  y <- rnorm(n_points/n_clusters, mean = set_m1, sd = set_sd)
  df4 <- data.frame(x, y)
  
  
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
  print(temp_plot +
          stat_density_2d(geom = "tile", aes(fill = after_stat(density)), contour = FALSE) +
          scale_fill_viridis_c() +
          geom_point(alpha = 1, color = "white") +
          guides(fill = "none") )
  # contours 
  print(temp_plot +
          geom_density_2d() +
          geom_point() )
  # elipse
  print(temp_plot +
          stat_ellipse(geom = "polygon", alpha = 0.15, level = 0.95, type = "norm") +
          geom_point(alpha = 1) )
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

# circular plot
GenCircle <- function(n_points, r, s){
  radius <- rnorm(n_points, mean = r, sd = s)
  
  theta <- runif(n_points, 0, 2*pi) 
  
  x <- radius * cos(theta)
  y <- radius * sin(theta)
  
  df <- data.frame(x, y)
  return(df)
}


for (i in 1:5) {
  df <- GenCircle(2000, 1, 0.1)
  scagnostics(df)
  print(DataPlotter(df))
}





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








