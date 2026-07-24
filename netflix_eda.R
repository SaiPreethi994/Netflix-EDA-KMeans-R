#Step 1: Libraries and datasets
#Import Dataset
install.packages("tidyverse")
install.packages("ggplot2")
install.packages("DataExplorer")
install.packages("corrplot")
library(tidyverse)
library(ggplot2)
library(DataExplorer)
library(corrplot)

#Step 2: Data collection
netflix <- read.csv("C:/Users/DELL/Downloads/eda1/netflix_titles.csv")

#Step 3: Data Understanding
dim(netflix)
head(netflix)
tail(netflix)
str(netflix)
names(netflix)
summary(netflix)
cat("Number of Rows:", nrow(netflix), "\n")
cat("Number of Columns:", ncol(netflix), "\n")
View(netflix)

#Step 4: Data Preprocessing
# Check missing values
colSums(is.na(netflix))

# Convert empty strings to NA
netflix[netflix == ""] <- NA

# Check missing values again
colSums(is.na(netflix))

# Check duplicate records
sum(duplicated(netflix))

# Remove duplicate records
netflix <- unique(netflix)

#Step 5: Statistical Analysis
summary(netflix)
table(netflix$type)
table(netflix$rating)
sort(table(netflix$country), decreasing = TRUE)[1:10]
sort(table(netflix$listed_in), decreasing = TRUE)[1:10]

#Step 6:EDA
#Univariate Analysis

#Movies VS TV Shows
ggplot(data = netflix, aes(x = type)) +
  geom_bar(fill = "red") +
  labs(
    title = "Movies vs TV Shows",
    x = "Content Type",
    y = "Count"
  )

#Ratings Distribution
barplot(table(netflix$rating),
        col = "skyblue",
        las = 2,
        main = "Ratings Distribution",
        xlab = "Rating",
        ylab = "Count")
country <- sort(table(netflix$country), decreasing = TRUE)[1:10]

#Top 10 Countries
barplot(country,
        col = "orange",
        las = 2,
        main = "Top 10 Countries",
        ylab = "Count")


#Bivariate Analysis.
#Movies VS TV Shows Rating
barplot(table(netflix$type, netflix$rating),
        beside = TRUE,
        col = c("red", "blue"),
        legend = rownames(table(netflix$type, netflix$rating)),
        main = "Movies vs TV Shows by Rating",
        xlab = "Rating",
        ylab = "Count")

#Top 10 Genres
barplot(sort(table(netflix$listed_in), decreasing = TRUE)[1:10],
        col = "green",
        las = 2,
        main = "Top 10 Genres",
        xlab = "Genre",
        ylab = "Count")

# Top 10 Directors
director <- sort(table(na.omit(netflix$director)), decreasing = TRUE)

barplot(director[1:10],
        col = "purple",
        las = 2,
        main = "Top 10 Directors",
        ylab = "Number of Titles")

# Netflix Titles Released Each Year

release <- table(netflix$release_year)

plot(release,
     type = "l",
     col = "blue",
     lwd = 2,
     main = "Netflix Titles Released Each Year",
     xlab = "Release Year",
     ylab = "Count")

#Distribution of Release Years
hist(netflix$release_year,
     col = "skyblue",
     main = "Distribution of Release Years",
     xlab = "Release Year")

#Movies VS TV shows Pie chart
pie(table(netflix$type),
    col = c("orange", "lightblue"),
    main = "Movies vs TV Shows")

#Release year by content type 
boxplot(release_year ~ type,
        data = netflix,
        col = c("orange", "skyblue"),
        main = "Release Year by Content Type",
        xlab = "Content Type",
        ylab = "Release Year")

#Correlation Analysis
numeric_data <- netflix[, sapply(netflix, is.numeric), drop = FALSE]

if(ncol(numeric_data) > 1){
  corrplot(cor(numeric_data), method = "circle")
}else{
  print("Correlation analysis is not applicable because only one numeric variable exists.")
}

#Step 7: Feature Engineering

# Create a copy of the dataset
ml_data <- netflix

# Convert the 'type' column into numeric values
# Movie = 1, TV Show = 0
ml_data$type <- ifelse(ml_data$type == "Movie", 1, 0)

# Extract only the numeric value from the duration column
# Example: "90 min" -> 90
#          "2 Seasons" -> 2
ml_data$duration_num <- as.numeric(gsub("[^0-9]", "", ml_data$duration))

# Select only the required features for clustering
ml_data <- ml_data[, c("type", "release_year", "duration_num")]

# Remove missing values
ml_data <- na.omit(ml_data)

# Display the transformed dataset
head(ml_data)
str(ml_data)
summary(ml_data)

# Step 8: Data Scaling

# Scale the numerical features
scaled_data <- scale(ml_data)

# Display the first few rows
head(scaled_data)

# Check summary
summary(scaled_data)
# Step 9: Elbow Method

set.seed(123)

wss <- numeric(10)

for(i in 1:10){
  wss[i] <- kmeans(
    scaled_data,
    centers = i,
    nstart = 25,
    iter.max = 100
  )$tot.withinss
}

plot(1:10,
     wss,
     type = "b",
     pch = 19,
     col = "blue",
     xlab = "Number of Clusters (K)",
     ylab = "Within Cluster Sum of Squares (WSS)",
     main = "Elbow Method")
# Step 10: Model Training (K-Means)

# Set seed for reproducibility
set.seed(123)

# Train the K-Means model
kmeans_model <- kmeans(
  scaled_data,
  centers = 3,
  nstart = 25,
  iter.max = 100
)

# Display the model
kmeans_model

#It gives cluster sizes
table(kmeans_model$cluster)

# Step 11: Model Evaluation

# Display cluster sizes
kmeans_model$size

# Display cluster centers
kmeans_model$centers

# Display Total Within Cluster Sum of Squares
kmeans_model$tot.withinss

# Display Between Cluster Sum of Squares
kmeans_model$betweenss

# Percentage of variance explained
kmeans_model$betweenss / kmeans_model$totss * 100
# Step 12: Cluster Visualization

ml_data$Cluster <- as.factor(kmeans_model$cluster)



#Netflix Content Clusters
ggplot(ml_data,
       aes(x = release_year,
           y = duration_num,
           color = Cluster)) +
  geom_point(size=3, alpha=0.7) +
  labs(
    title = "Netflix Content Clusters",
    x = "Release Year",
    y = "Duration"
  ) +
  theme_minimal()
# step 13: Decision Making

#The Elbow Method indicated that 3 clusters were optimal.
#K-Means successfully grouped Netflix titles into three distinct clusters.
#The clusters are formed based on content type, release year, and duration.
#These clusters can help Netflix organize similar content and support recommendation systems.
#The clustering results reveal patterns in the Netflix catalog that may be useful for content analysis.

# Step 14: Prediction (Cluster Assignment)

# Assign cluster labels to each record
ml_data$Predicted_Cluster <- kmeans_model$cluster

# Display the first 10 records
head(ml_data, 10)

# Conclusion
# The project successfully analyzed the Netflix dataset using EDA techniques
# and K-Means clustering. The analysis identified important trends in content
# type, genres, countries, release years, and grouped similar content into
# three clusters based on selected features.