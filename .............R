# 0.  Load libraries
library(dplyr)        # data wrangling
library(igraph)       # network construction & community detection
library(ggplot2)      # plotting

# 1.  Read data
caps <- quantile(listings$price, c(.01, .99), na.rm = TRUE)
listings <- listings %>%
  filter(price > caps[1], price < caps[2])
# 2.  Build bipartite incidence matrix (hosts × neighbourhoods)
M <- xtabs(~ host_id + neighbourhood, data = listings)

# 3.  Create bipartite graph
g_bip <- graph_from_biadjacency_matrix(M, directed = FALSE)
#    igraph automatically sets V(g_bip)$type:
#      FALSE = hosts (rows), TRUE = neighbourhoods (cols)

# 4.  Project to host‐only network
proj <- bipartite_projection(g_bip)
g_host <- proj$proj1    # hosts connected if they share ≥1 neighbourhood

# 5.  Detect communities among hosts
comm <- cluster_fast_greedy(g_host)
#   membership vector: which community each host_id belongs to
host_comm <- data.frame(
  host_id    = as.numeric(names(membership(comm))),
  community  = membership(comm)
)


# 6.  Join community labels back to listing‐level and compute stats
stats <- listings %>%
  inner_join(host_comm, by = "host_id") %>%
  group_by(community) %>%
  summarise(
    n_hosts      = n_distinct(host_id),
    n_listings   = n(),
    avg_price    = mean(price, na.rm = TRUE),
    avg_reviews  = mean(number_of_reviews_ltm, na.rm = TRUE)
  ) %>%
  ungroup()

# 7.  Bar‐plot: average price by community
ggplot(stats, aes(x = factor(community), y = avg_price, fill = factor(community))) +
  geom_col(show.legend = FALSE) +
  labs(
    title = "Average Nightly Price by Host Community",
    x = "Community ID",
    y = "Mean price (€)"
  ) +
  theme_minimal()

# 8.  Boxplot: price distribution per community
ggplot(
  listings %>% inner_join(host_comm, by = "host_id"),
  aes(x = factor(community), y = price, fill = factor(community))
) +
  geom_boxplot(outlier.size = 0.5) +
  labs(
    title = "Price Distribution Across Host Communities",
    x = "Community ID",
    y = "Nightly price (€)"
  ) +
  theme_minimal()






























######network plotting hosts-----
### 1. Ensure igraph is loaded
library(igraph)

# --- Assuming you already have:
#    g_host  : igraph object of the host‐only projection
#    comm    : community detection result from cluster_fast_greedy(g_host)

# 2. Prepare vertex attributes
V(g_host)$degree <- degree(g_host)          # node size
V(g_host)$community <- membership(comm)     # node colour

# 3. Choose a layout
set.seed(123)                               # for reproducible layout
layout_fr <- layout_with_fr(g_host)

# 4. Define a colour palette (one distinct colour per community)
n_comm <- length(unique(V(g_host)$community))
pal    <- rainbow(n_comm)

# 5. Plot!
plot(
  g_host,
  layout        = layout_fr,
  vertex.size   = 3,
  vertex.color  = pal[V(g_host)$community],
  vertex.label  = NA,
  edge.arrow.size = 0,
  main          = "Host–Host Network (projected) with Communities"
)

# 6. Add a legend
legend(
  x        = "topright",
  legend   = paste("Comm", sort(unique(V(g_host)$community))),
  col      = pal,
  pch      = 19,
  pt.cex   = 1.5,
  bty      = "n",
  title    = "Communities"
)
http://127.0.0.1:31503/graphics/dd9721b3-4aea-4dd6-8d2e-3954b7c17aa4.png



listings <- filter(listings, host_is_superhost != "")

ggplot(listings, aes(y = number_of_reviews, x = host_is_superhost, fill = host_is_superhost)) +
  geom_boxplot() + ylim(0, 500) + 
  theme_bw() 


