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
######adding host_sine, host_is_superhost, prerocessing----
listings <- listings_summary %>%
  left_join(listings_full, by = "id")

colnames(listings) <- gsub("\\.x$", "", colnames(listings))
colnames(listings) <- gsub("\\.y$", "", colnames(listings))

listings <- dplyr::select(listings, colnames(listings_summary), host_since, host_is_superhost)

#deleting na 
listings <- drop_na(listings,
                    id, latitude, longitude,
                    price, availability_365,
                    number_of_reviews, reviews_per_month,
                    minimum_nights, calculated_host_listings_count,
                    number_of_reviews_ltm, host_since,
                    host_is_superhost
)

#deleting rows with no reviews
listings <- filter(listings, number_of_reviews_ltm != 0)

#adding column of the years the host has been host
listings$host_since <- as.Date(listings$host_since)
today_date         <- Sys.Date()
listings$host_tenure <- as.numeric(difftime(today_date,
                                            listings$host_since,
                                            units = "days")) / 365
###########----- 3. Clean price outliers (optional, but keeps summaries robust)--------
caps <- quantile(listings$price, c(.01, .99), na.rm = TRUE)
listings <- listings %>%
  filter(price > caps[1], price < caps[2])

###########
get_mode <- function(x) {
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}

#median----
nbh_medians <- listings %>%
  group_by(neighbourhood) %>%
  summarise(median_price = median(price, na.rm = TRUE)) %>%
  arrange(neighbourhood)          # sort alphabetically

ggplot(nbh_medians, aes(x = reorder(neighbourhood, median_price),
                        y = median_price,
                        fill = neighbourhood)) +
  geom_col() +
  coord_flip() +
  labs(title = "Median Price by Neighbourhood",
       x = NULL, y = "Median nightly price ($)") +
  theme_bw() +
  theme(legend.position = "none")

####mean----
nbh_means <- listings %>%
  group_by(neighbourhood) %>%
  summarise(mean_price = mean(price, na.rm = TRUE)) %>%
  arrange(neighbourhood)   
ggplot(nbh_means, aes(x = reorder(neighbourhood, mean_price),
                        y = mean_price,
                        fill = neighbourhood)) +
  geom_col() +
  coord_flip() +
  labs(title = "Mean Price by Neighbourhood",
       x = NULL, y = "Mean nightly price ($)") +
  theme_bw() +
  theme(legend.position = "none") + ylim()



######mode----
nbh_modes <- listings %>%
  group_by(neighbourhood) %>%
  summarise(mode_price = get_mode(price)) %>%
  arrange(neighbourhood) 

ggplot(nbh_modes, aes(x = reorder(neighbourhood, mode_price),
                      y = mode_price,
                      fill = neighbourhood)) +
  geom_col() +
  coord_flip() +
  labs(title = "Mode Price by Neighbourhood",
       x = NULL, y = "Mode nightly price ($)") +
  theme_minimal() +
  theme(legend.position = "none") + ylim(0, 110)




# Plot the overall price distribution:-----
#logged
ggplot(listings, aes(x = log(price))) +
  geom_histogram(aes(y = ..density..),
                 binwidth = 10,
                 fill = "steelblue",
                 color = "white",
                 alpha = 0.7) +
  geom_density(color = "darkred", size = 1) +
  labs(
    title = "Distribution of Nightly Prices (All Listings)",
    x = "Price (€)",
    y = "Density"
  ) +
  theme_bw() + xlim(3, 7)


ggplot(listings, aes(x = price)) +
  geom_histogram(aes(y = ..density..),
                 binwidth = 10,
                 fill = "steelblue",
                 color = "white",
                 alpha = 0.7) +
  geom_density(color = "darkred", size = 1) +
  labs(
    title = "Distribution of Nightly Prices (All Listings)",
    x = "Price (€)",
    y = "Density"
  ) +
  theme_bw() 
