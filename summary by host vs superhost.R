# 0.  Load libraries
library(dplyr)
library(ggplot2)

# 1.  Read data-----
listings_summary <- read.csv("D:/Downloads/listings.csv", stringsAsFactors = F)
listings_full <- read.csv("D:/Applications/R/R projects/datasets/listings.csv", stringsAsFactors = F)

###adding host_sine, host_is_superhost----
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

listings <- filter(listings, number_of_reviews_ltm != 0)


listings$host_since <- as.Date(listings$host_since)
today_date         <- Sys.Date()
listings$host_tenure <- as.numeric(difftime(today_date,
                                            listings$host_since,
                                            units = "days")) / 365

#removing empty----
listings <- filter(listings, host_is_superhost != "")

# 2.  Listing-level metrics----
listings2 <- listings %>%
  mutate(
    # a) occupancy rate = proportion of days booked
    occupancy_rate = (365 - availability_365) / 365,
    # b) estimated annual revenue (€)
    est_revenue     = (365 - availability_365) * price,
    # c) popularity proxy
    popularity      = number_of_reviews_ltm,
    # d) z-scores for performance composite
    occ_z           = as.numeric(scale(occupancy_rate)),
    pop_z           = as.numeric(scale(popularity)),
    performance     = occ_z + pop_z
  )



# 3.  Host-level summary (including superhost badge)
host_summary <- listings2 %>%
  group_by(host_id, host_name) %>%
  summarise(
    host_superhost  = ifelse(first(host_is_superhost) == "t", "Yes", "No"),
    n_listings      = n(),
    total_revenue   = sum(est_revenue, na.rm = TRUE),
    avg_popularity  = mean(popularity,  na.rm = TRUE),
    avg_performance = mean(performance, na.rm = TRUE)
  ) %>%
  ungroup()

# 4.  Tabular comparison by superhost status
host_summary %>%
  group_by(host_superhost) %>%
  summarise(
    count_hosts          = n(),
    mean_revenue         = mean(total_revenue),
    median_revenue       = median(total_revenue),
    mean_popularity      = mean(avg_popularity),
    mean_performance     = mean(avg_performance)
  ) %>%
  print()

# 5.  Boxplots: total revenue and performance by badge
ggplot(host_summary,
             aes(x = host_superhost, y = total_revenue, fill = host_superhost)) +
  geom_boxplot(outlier.size = 0.5) +
  labs(title = "Total Estimated Revenue by Superhost Status",
       x     = "Superhost?",
       y     = "Annual Revenue ($)",
       fill = "Superhost") +
  theme_bw() +
  theme(legend.position = "none") + ylim(0, 250000)

ggplot(host_summary,
             aes(x = host_superhost, y = avg_performance, fill = host_superhost)) +
  geom_boxplot(outlier.size = 0.5) +
  labs(title = "Performance Score by Superhost Status",
       x     = "Superhost?",
       y     = "Performance (Occupancy rate + popularity)") +
  theme_bw() +
  theme(legend.position = "none") + ylim(0, 6)



# 1.  ANOVA: total revenue by superhost status
aov_rev <- aov(total_revenue ~ host_superhost, data = host_summary)
cat("\n--- ANOVA: Total Revenue by Superhost ---\n")
summary(aov_rev)

# Post-hoc (though two groups only)
cat("\n--- Tukey HSD: Total Revenue ---\n")
TukeyHSD(aov_rev)

# 2.  ANOVA: composite performance by superhost status
aov_perf <- aov(avg_performance ~ host_superhost, data = host_summary)
cat("\n--- ANOVA: Performance by Superhost ---\n")
summary(aov_perf)

cat("\n--- Tukey HSD: Performance ---\n")
TukeyHSD(aov_perf)

tbl = table(superhostrevenue = host_summary$avg_performance, superhost = host_summary$host_superhost)
chisq.test(tbl)
