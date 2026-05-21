library(igraph)
library(dplyr)
library(ggplot2)
library(e1071)
library(tidyr)
library(stringr)
library(gplots)
library(MASS)
library(randomForest)
library(cluster)
library(mclust)
library(reshape2)
library(factoextra)

#ddd <- read.csv("D:/Downloads/neighbourhoods.csv")
listings_summary <- read.csv("D:/Downloads/listings.csv", stringsAsFactors = F)
listings_full <- read.csv("D:/Applications/R/R projects/datasets/listings.csv", stringsAsFactors = F)


# Add a column from x to y by matching "id"
listings <- listings_summary %>%
  left_join(listings_full, by = "id")

# Assume df is your dataframe with columns like 'price.x', 'price.y'
colnames(listings) <- gsub("\\.x$", "", colnames(listings))
colnames(listings) <- gsub("\\.y$", "", colnames(listings))


listings <- dplyr::select(listings, colnames(listings_summary), host_since, host_is_superhost)


listings <- drop_na(listings,
                    id, latitude, longitude,
                    price, availability_365,
                    number_of_reviews, reviews_per_month,
                    minimum_nights, calculated_host_listings_count,
                    number_of_reviews_ltm, host_since,
                    host_is_superhost
)

#adding column of the years the host has been host
listings$host_since <- as.Date(listings$host_since)
today_date         <- Sys.Date()
listings$host_tenure <- as.numeric(difftime(today_date,
                                            listings$host_since,
                                            units = "days")) / 365

listings <- filter(listings, number_of_reviews_ltm != 0)
listings <- drop_na(listings, host_tenure)

###main----

nbh_metrics <- listings %>%
  group_by(neighbourhood) %>%
  summarise(
    median_price       = median(price, na.rm = TRUE),
    avg_reviews_month  = mean(reviews_per_month, na.rm = TRUE),
    avg_availability   = mean(availability_365, na.rm = TRUE),
    host_exp = mean(host_tenure)
  ) %>%
  drop_na() %>%
  ungroup()


# remove neighbourhood names and scale numeric columns
nbh_scaled <- scale(nbh_metrics %>% dplyr::select(-neighbourhood))

# compute Euclidean dissimilarity
diss_mat <- daisy(nbh_scaled, metric = "euclidean")

cor(cophenetic(hc), diss_mat)


# hierarchical clustering with Ward’s method
hc <- hclust(diss_mat, method = "ward.D2")

# plot dendrogram with neighbourhood labels
plot(hc,
     labels  = nbh_metrics$neighbourhood,
     main    = c("Market Type Segmentation of Rome Neighbourhoods", "k = 4"),
     xlab    = "Neighbourhood names",
     ylab = "",
     col = "black",
     sub     = "")



k <- 4
clusters <- cutree(hc, k = k)

# add rectangles to the plot
rect.hclust(hc, k = k, border = c("darkred", "darkblue", "purple", "green"))



# 2D cluster plot using the same scaled data
clusplot(nbh_scaled, clusters,
         xlab = "PC1",
         ylab = "PC2",
         color   = TRUE, 
         shade   = TRUE,
         labels  = 2, 
         lines   = 0,
         main    = "Clusplot: Neighbourhood Market Type Segmentation")




# correlation among the three metrics
cor_mat <- cor(nbh_metrics %>% dplyr::select(-neighbourhood))


melted <- melt(cor_mat, varnames = c("Metric1","Metric2"), value.name = "Corr")

label_map <- c(
  median_price       = "Median Price ($)",
  avg_reviews_month  = "Avg Reviews / Month",
  avg_availability   = "Avg Availability / 365 days",
  host_exp           = "Host Tenure (yrs)"
)

ggplot(melted, aes(x = Metric1, y = Metric2, fill = Corr)) +
  geom_tile() +
  scale_fill_gradient2(
    low      = "blue",
    mid      = "white",
    high     = "red",
    midpoint = 0,
    limits   = c(-1, 1),
    name     = "Correlation"
  ) +
  scale_x_discrete(
    name   = "Metrics (X)",
    labels = label_map
  ) +
  scale_y_discrete(
    name   = "Metrics (Y)",
    labels = label_map
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 30, hjust = 1),
    plot.title  = element_text(face = "bold")
  ) +
  ggtitle("Correlations: Price ~ Reviews ~ Availability ~ Host Experience")

