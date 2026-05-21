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

#ddd <- read.csv("D:/Downloads/neighbourhoods.csv")-----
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


#adding coludrop_na()#adding column of the years the host has been host
listings$host_since <- as.Date(listings$host_since)
today_date         <- Sys.Date()
listings$host_tenure <- as.numeric(difftime(today_date,
                                            listings$host_since,
                                            units = "days")) / 365

listings <- drop_na(listings, host_tenure)

####making numeric fields----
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

###sampling----
set.seed(42)  # for reproducibility
listings <- listings %>% sample_n(500)


# ---------------------------------FOURTH QUESTION ---------------------------------------------------------


#── 1.preprocess ---------------------------------------------------

# convert lat/long → approximate meters
# 1° lat ≈ 111 000 m; 1° lon ≈ 111 000 × cos(lat)
listings <- listings %>%
  mutate(
    lat_m = latitude * 111000,
    lon_m = longitude * 111000 * cos(latitude * pi/180),
    # assign each point to a 200 m cell
    cell_x = floor(lat_m/500),
    cell_y = floor(lon_m/500),
    microhood = paste(cell_x, cell_y, sep = "_")
  )

#── 2compute median price per microhood & flag undercutters ---------------
listings <- listings %>%
  group_by(microhood) %>%
  mutate(
    median_price = median(price, na.rm = TRUE),
    undercut = price <= 0.8 * median_price
  ) %>%
  ungroup()

#── 3. Build edge list (only same‐cell pairs) -------------------------------
edges <- listings %>%
  filter(undercut) %>%             # only from TRUE undercut nodes
  dplyr::select(from = id, microhood) %>%
  inner_join(
    listings %>% dplyr::select(to = id, microhood),
    by = "microhood"
  ) %>%
  filter(from != to) %>%           # drop self-loops
  distinct(from, to)    


#── 4. Create igraph & compute metrics --------------------------------------

g2 <- graph_from_data_frame(
  edges,
  vertices = listings %>% mutate(name = id),
  directed = TRUE
)
g <- simplify(g2, remove.multiple = T, remove.loops = T)
# Step 4: quick summary
#cat("Nodes:", vcount(g), "  Edges:", ecount(g2), "\n")
#print(summary(g))

# now rebuild coords so rows line up with V(g)$name
coords <- listings %>%
  # filter down to just the nodes in your graph
  filter(id %in% V(g)$name) %>%
  # reorder to exactly match the vertex ordering
  slice(match(V(g)$name, id)) %>%
  dplyr::select(longitude, latitude) %>%
  as.matrix()


# Step 5: simple base‐R plot
plot(
  g,
  layout = coords,
  vertex.label   = NA,
  vertex.size    = 2,
  vertex.color   = ifelse(V(g)$undercut, "firebrick", "steelblue"),
  edge.arrow.size= 0.4,
  edge.color = "black",
  main           = "Lisitings network: Undercutters → Same‐Cell Listings(Sampled)"
)
legend(
  "topleft",
  legend = c("Undercutter","Normal"),
  pch    = 21,                              # circle with fill + border
  pt.cex = 1.5,                             # point size
  pt.bg  = c("firebrick","steelblue"),      # fill colours
  col    = "black",                         # border colour
  bty    = "n"
  
)


  # pt.bg = # node‐level metrics
V(g)$degree    <- degree(g)
V(g)$closeness <- closeness(g)
V(g)$betweenness <- betweenness(g)
hs <- hub_score(g)$vector
as <- authority_score(g)$vector
V(g)$hub_score       <- hs
V(g)$authority_score <- as

# global metrics
net_metrics <- list(
  density      = edge_density(g),
  reciprocity  = reciprocity(g),
  transitivity = transitivity(g, type="global"),
  triad_census = triad_census(g),
  diameter     = diameter(g)
)
print(net_metrics)

#── 6. Map of Rome + points ------------------------------------------------
rome_map <- map_data("italy")  # broad Italy; we'll zoom in to bbox of listings

bbox <- with(listings,
             c(min(longitude), max(longitude),
               min(latitude),  max(latitude)))

ggplot() +
  geom_polygon(data = rome_map, aes(x=long, y=lat, group=group),
               fill="grey95", color="grey70") +
  coord_quickmap(xlim = bbox[1:2], ylim = bbox[3:4]) +
  geom_point(data = listings, 
             aes(x = longitude, y = latitude, color = undercut),
             size = 1.5, alpha = 0.7) +
  scale_color_manual(values = c("FALSE"="navy","TRUE"="red")) +
  labs(title = "Rome listings: undercut vs others",
       color = "Undercut\n(≤0.8×median)") +
  theme_bw()

#── 7. Boxplots: availability & reviews by undercut -------------------------
p1 <- ggplot(listings, aes(x = undercut, y = availability_365)) +
  geom_boxplot() + labs(x="Undercut", y="Availability (days/y)")
ggplot(listings, aes(x = undercut, y = availability_365, fill = undercut)) +
  geom_boxplot() + labs(x="Undercut", y="Availability (days/y)", fill="Undercut", title = "Availabiity for 365 days")

p2 <- ggplot(listings, aes(x = undercut, y = number_of_reviews)) +
  geom_boxplot() + labs(x="Undercut", y="Total reviews")
ggplot(listings, aes(x = undercut, y = number_of_reviews, fill = undercut)) +
  geom_boxplot() + labs(x="Undercut", y="Number of reviews", fill = "Undercut", title = "Total reviews") +
  ylim(0, 750)

p3 <- ggplot(listings, aes(x = undercut, y = reviews_per_month)) +
  geom_boxplot() + labs(x="Undercut", y="Reviews per Month")
ggplot(listings, aes(x = undercut, y = reviews_per_month, fill = undercut)) +
  geom_boxplot() + labs(x="Undercut", y="Number of reviews", fill = "Undercut", title = "Review per Month")

p4 <- ggplot(listings, aes(x = undercut, y = number_of_reviews_ltm)) +
  geom_boxplot() + labs(x="Undercut", y="Reviews last year")
ggplot(listings, aes(x = undercut, y = number_of_reviews_ltm, fill = undercut)) +
  geom_boxplot() + labs(x="Undercut", y="Number of reviews", fill = "Undercut", title = "Number of reviews for last 365 days")

gridExtra::grid.arrange(p1, p2, p3, p4, ncol=4)

#── 8. Impact tests (ANOVA) ------------------------------------------------
for (m in c("availability_365","number_of_reviews",
            "reviews_per_month","number_of_reviews_ltm")) {
  cat("\n===", m, "===\n")
  aov_res <- aov(as.formula(paste(m, "~ undercut")), data = listings)
  print(summary(aov_res))
}

#── 9.eXPERIMENTALS----



# 1) Build the shared-host edge list
edges_host <- listings %>%
  dplyr::select(id, host_id) %>%
  inner_join(dplyr::select(listings, id, host_id), by = "host_id") %>%
  filter(id.x != id.y) %>%
  distinct(from = id.x, to = id.y)

# 2) Create the graph, including undercut as a vertex attribute
g_host <- graph_from_data_frame(
  d = edges_host,
  directed = FALSE,
  vertices = listings %>%
    mutate(
      name    = as.character(id),
      undercut = as.logical(undercut)
    ) %>%
    dplyr::select(name, undercut)
)
g_host <- simplify(g_host)

# 3) Extract coords in the same order igraph uses
coords_host <- listings %>%
  filter(id %in% V(g_host)$name) %>%
  slice(match(V(g_host)$name, id)) %>%
  dplyr::select(longitude, latitude) %>%
  as.matrix()

#####
# 1. Build the “same‐microhood” edge list
cell_edges <- listings %>%
  dplyr::select(id, microhood) %>%
  inner_join(dplyr::select(listings, id, microhood), by = "microhood") %>%
  filter(id.x != id.y) %>%
  distinct(from = id.x, to = id.y)

# 2. Extract node coords + undercut flag
nodes_df <- listings %>%
  transmute(
    id_str   = as.character(id),
    lon      = longitude,
    lat      = latitude,
    undercut = as.logical(undercut)
  )

# 3. Build edge‐coordinate frame
edges_coords <- cell_edges %>%
  mutate(
    from = as.character(from),
    to   = as.character(to)
  ) %>%
  left_join(nodes_df, by = c("from" = "id_str")) %>%
  rename(lon_from = lon, lat_from = lat) %>%
  left_join(nodes_df, by = c("to"   = "id_str")) %>%
  rename(lon_to   = lon, lat_to   = lat)

# 4. Plot canvas (zoom into your box)
plot(
  NA,
  xlim = c(12.44, 12.56),
  ylim = c(41.85, 41.94),
  xlab = "Longitude",
  ylab = "Latitude",
  asp  = 1,
  main = "Shared Microhood Network (Undercutters in Red)"
)

# 5. Draw all same‐cell links
with(edges_coords, 
     segments(
       x0 = lon_from, y0 = lat_from,
       x1 = lon_to,   y1 = lat_to,
       col = "black", lwd = 0.3
     )
)

# 6. Overlay nodes, coloring undercut vs. normal
with(nodes_df, 
     points(
       lon, lat,
       pch  = 21,
       bg   = ifelse(undercut, "firebrick", "blue"),
       col  = "black",
       cex  = 0.6
     )
)

# 7. Legend
legend(
  "bottomleft",
  legend = c("Undercutter", "Normal"),
  pch    = 21,
  pt.bg  = c("firebrick", "blue"),
  pt.cex = 1,
  bty    = "n"
)





