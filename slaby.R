library(igraph)
library(dplyr)
library(ggplot2)
library(e1071)
library(tidyr)
library(stringr)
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

listings <- select(listings, colnames(listings_summary), host_since, host_is_superhost, amenities)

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
# 0.2 Clean numeric fields
listings <- listings %>%
  mutate(
    price              = as.numeric(str_replace_all(price, "[$,]", "")),
    availability_365   = as.integer(availability_365),
    number_of_reviews  = as.integer(number_of_reviews),
    reviews_per_month  = as.numeric(reviews_per_month),
    minimum_nights     = as.integer(minimum_nights),
    calculated_host_listings_count = as.integer(calculated_host_listings_count)
  ) %>%
  # 0.3 Keep only rows with our 7 core vars non-missing
  drop_na(
    id, latitude, longitude,
    price, availability_365,
    number_of_reviews, reviews_per_month,
    minimum_nights, calculated_host_listings_count
  )

set.seed(42)  # for reproducibility
listings <- listings %>% sample_n(100)


# ----------------------------Amenity Bundle and Price relation ---------------------------------------
listings <- listings %>%
  mutate(
    # remove leading [ and trailing ], then remove \" markers
    amenities_clean = amenities %>%
      str_remove_all("^\\[|\\]$") %>%
      str_remove_all('\\"')
  )

listings$amenities_clean

amenity_long <- listings %>%
  dplyr::select(id, amenities_clean) %>%
  separate_rows(amenities_clean, sep = ",\\s*") %>%
  rename(amenity = amenities_clean) %>%
  filter(amenity != "")

# 3. Incidence: table of presence (1) / absence (0)
X <- xtabs(~ id + amenity, data = amenity_long) %>%
  as.matrix()

library(igraph)

# 4. Adjacency for amenities
A <- crossprod(X)  
diag(A) <- 0   # drop self-loops

# 5. Graph object: weighted, undirected
g_amen <- graph_from_adjacency_matrix(
  A,
  mode      = "undirected",
  weighted  = TRUE,
  diag      = FALSE
)
head(g_amen)


# 6. Basic metrics
density       <- edge_density(g_amen)
avg_path      <- mean_distance(g_amen)
deg_dist      <- degree(g_amen)
triads        <- triad_census(g_amen)

list(
  density   = density,
  avg_path  = avg_path,
  deg_quant = summary(deg_dist),
  triads    = triads
)


# 7. Detect communities
cl <- cluster_fast_greedy(g_amen, weights = E(g_amen)$weight)

# 8. Extract bundle membership
bundle_df <- data.frame(
  amenity = names(membership(cl)),
  bundle  = membership(cl)
)

# 9. Map bundles back to listings
listing_bundles <- amenity_long %>%
  left_join(bundle_df, by = "amenity") %>%
  group_by(id) %>%
  count(bundle) %>%
  slice_max(n, n = 1) %>%        # pick the dominant bundle
  ungroup() %>%
  dplyr::select(id, bundle)


###
library(MASS)
fit <- rlm(
  log(price) ~ factor(bundle)
  + poly(latitude, 4) + poly(longitude, 4)
  + room_type + host_is_superhost,
  data = sampled_listings %>%
    left_join(listing_bundles, by = "id")
)
summary(fit)


# Remove “$” and “,” then coerce to numeric
#sampled_listings$price <- as.numeric(gsub("[$,]", "", sampled_listings$price))
# Check
#head(sampled_listings$price)


#1 Heat-map of Amenity Co-occurrence
# A is your amenity × amenity weighted adjacency (from Step 3)
heatmap.2(
  A,
  trace       = "none",
  col         = bluered(100),
  density.info= "none",
  key.title   = "Co-occurrence",
  margins     = c(8, 8)
)



#2 Amenity Network Graph (Communities)
set.seed(42)
V(g_amen)$color <- membership(cl)       # colour by bundle
V(g_amen)$size  <- log(degree(g_amen)+1)*2
l <- layout_with_lgl(g_amen)
l <- norm_coords(l, ymin=-1, ymax=1, xmin=-1, xmax=1)
par(mfrow=c(1,1), mar=c(1,1,1,1))

plot(
  g_amen,
  vertex.label   = NA,
  vertex.frame.color = NA,
  edge.width     = E(g_amen)$weight / max(E(g_amen)$weight) * 2,
  layout         = layout_with_lgl(g_amen)
)
legend(
  "topleft",
  legend = paste0("Bundle ", sort(unique(membership(cl)))),
  col    = unique(V(g_amen)$color),
  pch    = 19, pt.cex = 1.5, bty = "n"
)



#3 Community Size Bar-Chart
bundle_sizes <- listing_bundles %>%
  count(bundle) %>%
  arrange(desc(n))

ggplot(bundle_sizes, aes(x = reorder(bundle, -n), y = n)) +
  geom_col(fill = "steelblue") +
  labs(
    x = "Amenity Bundle ID",
    y = "Number of Listings",
    title = "Listing Counts per Amenity Bundle"
  ) +
  theme_minimal()



#4 Degree Distribution of Amenity Network
deg_df <- data.frame(degree = degree(g_amen))
ggplot(deg_df, aes(x = degree)) +
  geom_histogram(binwidth = 1, fill = "darkgreen", color = "white") +
  scale_x_log10() + scale_y_log10() +
  labs(
    x = "Amenity Degree",
    y = "Frequency",
    title = "Log-Log Degree Distribution of Amenity Network"
  ) +
  theme_minimal()


#Triad Census Bar-Chart
tc <- triad_census(g_amen)
tc_df <- data.frame(
  triad_type = names(tc),
  count      = as.integer(tc)
)
ggplot(tc_df, aes(x = triad_type, y = count)) +
  geom_col(fill = "orchid") +
  labs(
    x = "Triad Type",
    y = "Count",
    title = "Triad Census of Amenity Network"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))



#Boxplot of log-Price by Bundle
df_fit <- listings %>%
  left_join(listing_bundles, by = "id") %>%
  filter(!is.na(bundle)) %>%
  mutate(log_price = log(price))

ggplot(df_fit, aes(x = factor(bundle), y = log_price)) +
  geom_boxplot(fill = "lightblue") +
  labs(
    x = "Amenity Bundle ID",
    y = "Log(Price)",
    title = "Price Distributions across Amenity Bundles"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))





