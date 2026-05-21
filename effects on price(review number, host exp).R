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

###adding host_sine, host_is_superhost----
# Add a column from x to y by matching "id"
listings <- listings_summary %>%
  left_join(listings_full, by = "id")

# Assume df is your dataframe with columns like 'price.x', 'price.y'
colnames(listings) <- gsub("\\.x$", "", colnames(listings))
colnames(listings) <- gsub("\\.y$", "", colnames(listings))


listings <- select(listings, colnames(listings_summary), host_since, host_is_superhost)

listings <- drop_na(listings,
  id, latitude, longitude,
  price, availability_365,
  number_of_reviews, reviews_per_month,
  minimum_nights, calculated_host_listings_count,
  number_of_reviews_ltm, host_since,
  host_is_superhost
)

listings <- filter(listings, number_of_reviews_ltm != 0)


listings$host_since <- as.Date(listings$host_since)
today_date         <- Sys.Date()
listings$host_tenure <- as.numeric(difftime(today_date,
                                            listings$host_since,
                                            units = "days")) / 365
###sampling----
set.seed(42)  # for reproducibility
listings <- listings %>% sample_n(1000)



###price anomalies removing----
price_cap <- quantile(listings$price, c(.01, .99), na.rm = TRUE)
listings  <- listings |>
  filter(price > price_cap[1], price < price_cap[2]) |>     # drop extreme 1% tails
  mutate(
    log_reviews   = log1p(number_of_reviews_ltm),            # log(1 + reviews_last_12m)
    superhost     = factor(ifelse(host_is_superhost == "t",
                                  "Yes", "No")),
    neighbourhood = factor(neighbourhood)
  ) |>
  drop_na(price, log_reviews, host_tenure, neighbourhood, superhost)

#####main----


ggplot(listings,
       aes(x = number_of_reviews, y = price, colour = superhost)) +
  geom_point(alpha = .35) +
  geom_smooth(method = "lm", se = FALSE) +
  scale_colour_brewer(palette = "Set1") +
  labs(title = "Price vs. log(Reviews) by Super-host badge",
       x = "log(1 + reviews in last 12 m)",
       y = "Nightly price (€)") +
  theme_minimal() +
  facet_wrap(vars(neighbourhood))





model_full <- lm(price ~ log_reviews + host_tenure +
                   superhost  +
                   superhost:log_reviews,
                 data = listings)

print(summary(model_full))


print(anova(model_full))


aov_nb <- aov(price ~ neighbourhood, data = listings)
print(head(TukeyHSD(aov_nb)$neighbourhood))

