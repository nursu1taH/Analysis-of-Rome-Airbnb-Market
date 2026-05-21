library(dplyr)
library(igraph)
listings <- sample_n(listings_agency, 100)
# 1) Build the edge‐list: pair up every two listings with the same host
edges_host <- listings %>%
  select(id, host_id) %>%
  inner_join(select(listings, id, host_id), by = "host_id") %>%
  filter(id.x != id.y) %>%
  distinct(from = id.x, to = id.y)

# 2) Create igraph object (undirected)
g_host <- graph_from_data_frame(
  edges_host,
  directed = FALSE,
  vertices = listings %>% mutate(name = id)
)
g_host <- simplify(g_host)  # remove self‐loops and duplicates

# 3) Extract coords matrix in the same order as V(g_host)$name
coords_host <- listings %>%
  filter(id %in% V(g_host)$name) %>%
  slice(match(V(g_host)$name, id)) %>%
  select(longitude, latitude) %>%
  as.matrix()

# 4) Draw the network
plot(
  g_host,
  layout         = coords_host,
  vertex.size    = 3,
  vertex.label   = NA,
  vertex.color   = "steelblue",
  edge.color     = "grey70",
  edge.width     = 0.5,
  main           = "Listing–Listing Network: Shared Hosts"
)

