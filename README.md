# Analysis of Rome Airbnb Market

This repository contains an exploratory analysis of the Airbnb market in Rome, with the main results presented in the slide deck [`Rome Airbnb Market Analysis.pdf`](Rome%20Airbnb%20Market%20Analysis.pdf). The project combines listing-level Airbnb data, host information, spatial grouping, statistical testing, clustering, and network analysis to describe pricing, performance, and competitive behavior across Rome neighbourhoods.

## Main Deliverable

The primary output is the PDF presentation:

**[`Rome Airbnb Market Analysis.pdf`](Rome%20Airbnb%20Market%20Analysis.pdf)**

The slide deck summarizes the project in a presentation-ready format:

- Dataset overview: roughly 34,500 Rome Airbnb listings across 15 municipal neighbourhoods, covering listing IDs, coordinates, neighbourhoods, room types, prices, review activity, host data, and Superhost status.
- Research questions:
  - Do Superhosts and non-Superhosts differ in performance and estimated revenue?
  - How do price statistics compare across Rome neighbourhoods?
  - How do lower-priced listings behave within local spatial blocks?
- Data transformation workflow: joining listing datasets, removing missing and inactive observations, converting prices and dates, deriving host tenure, creating performance metrics, sampling for network analysis, and scaling variables for clustering.
- Superhost analysis: compares estimated annual revenue and a performance score based on occupancy and recent review activity.
- Neighbourhood analysis: compares mean, median, and modal nightly prices, highlighting expensive central areas and lower-priced outer districts.
- Neighbourhood segmentation: clusters areas using median price, reviews per month, annual availability, and host experience.
- Microhood undercut analysis: groups listings into approximately 500m x 500m spatial cells and compares listings priced at or below 80% of the local median against other listings.

## Key Findings From The Slides

- Superhosts show significantly higher average performance scores than non-Superhosts, based on the slide-reported ANOVA result of `F = 38.3, p << 0.001`.
- Superhosts do not show significantly higher estimated total revenue than non-Superhosts, based on the slide-reported result of `F = 0.88, p ~= 0.35`.
- Centro Storico appears among the most expensive areas, with the deck reporting a mean nightly price near `$160` and median near `$133`.
- Undercut listings, defined as listings priced at or below 80% of the local microhood median, show statistically significant differences in total reviews and availability compared with non-undercut listings.
- The spatial/network sections suggest that local price competition can be studied more clearly at a micro-neighbourhood level than at a broad municipal level.

## Repository Contents

| Path | Description |
| --- | --- |
| [`Rome Airbnb Market Analysis.pdf`](Rome%20Airbnb%20Market%20Analysis.pdf) | Final slide deck and main project output. |
| [`summary by host vs superhost.R`](summary%20by%20host%20vs%20superhost.R) | Builds host-level performance and revenue summaries, compares Superhosts and non-Superhosts, and runs ANOVA tests. |
| [`median mode mean.R`](median%20mode%20mean.R) | Calculates and visualizes mean, median, and mode nightly prices by neighbourhood. |
| [`neighbourhood clustering by statisitcs.R`](neighbourhood%20clustering%20by%20statisitcs.R) | Performs neighbourhood segmentation using scaled market metrics and hierarchical clustering. |
| [`below 80% of median.R`](below%2080%25%20of%20median.R) | Creates 500m x 500m microhoods, flags undercut listings, builds listing networks, and compares undercut vs non-undercut outcomes. |
| [`effects on price(review number, host exp).R`](effects%20on%20price(review%20number,%20host%20exp).R) | Models price using review activity, host tenure, Superhost status, and neighbourhood effects. |
| [`slaby.R`](slaby.R) | Explores amenity co-occurrence networks and amenity bundle relationships with price. |
| [`agencies.R`](agencies.R) | Builds a shared-host listing network from a sample of agency-like listings. |
| [`plots/`](plots/) | Exported figures used during analysis and slide preparation. |
| [`output plots/`](output%20plots/) | Additional exported clustering and neighbourhood-summary figures. |
| [`LICENSE`](LICENSE) | MIT license. |

## Analysis Themes

### 1. Superhost Performance

The host analysis estimates:

- Occupancy rate as `(365 - availability_365) / 365`
- Estimated annual revenue as `(365 - availability_365) * price`
- Popularity from `number_of_reviews_ltm`
- A composite performance score using scaled occupancy and popularity

These metrics are aggregated to the host level and compared between Superhosts and non-Superhosts.

### 2. Neighbourhood Pricing

The price-summary scripts compare Rome neighbourhoods using:

- Mean nightly price
- Median nightly price
- Modal nightly price
- Price distributions after outlier filtering

This section supports the slide discussion about central high-price areas versus lower-price outer districts.

### 3. Neighbourhood Clustering

Neighbourhoods are segmented with hierarchical clustering using four market indicators:

- Median nightly price
- Average reviews per month
- Average annual availability
- Average host experience

The generated dendrograms, cluster plots, and correlation heatmaps are stored in the plot folders.

### 4. Microhood Undercut Analysis

The undercut analysis converts latitude and longitude into approximate meter-based coordinates, creates local 500m x 500m grid cells, and labels listings as undercutters when:

```text
price <= 0.8 * median_price_in_microhood
```

It then compares undercut and non-undercut listings by availability, total reviews, reviews per month, and recent reviews.

### 5. Network Analysis

Several scripts use `igraph` to model relationships among listings or amenities:

- Shared-host listing networks
- Undercutter-to-local-listing networks
- Amenity co-occurrence networks
- Amenity community detection and bundle assignment

These network views complement the statistical analysis by showing how listings relate spatially, operationally, or through shared features.

## Data Notes

The raw Airbnb datasets are not included in this repository. The R scripts currently reference local absolute paths such as:

```r
read.csv("D:/Downloads/listings.csv")
read.csv("D:/Applications/R/R projects/datasets/listings.csv")
```

To rerun the analysis, download the relevant Rome Airbnb listing datasets and update the `read.csv()` paths in each script to match your local machine. The scripts expect at least the following fields:

- `id`
- `host_id`
- `host_name`
- `host_since`
- `host_is_superhost`
- `latitude`
- `longitude`
- `neighbourhood`
- `room_type`
- `price`
- `availability_365`
- `number_of_reviews`
- `reviews_per_month`
- `number_of_reviews_ltm`
- `minimum_nights`
- `calculated_host_listings_count`
- `amenities`

## R Packages

The scripts use the following R packages:

```r
library(dplyr)
library(ggplot2)
library(igraph)
library(tidyr)
library(stringr)
library(cluster)
library(factoextra)
library(reshape2)
library(gplots)
library(MASS)
library(randomForest)
library(mclust)
library(e1071)
```

Some scripts also use functions from packages such as `gridExtra` and map data from `ggplot2`.

## Reproducing The Work

1. Clone this repository.
2. Download the Rome Airbnb listing datasets used for the project.
3. Update the dataset paths inside the R scripts.
4. Install the required R packages.
5. Run the scripts for the analysis section you want to reproduce.
6. Review the generated charts alongside [`Rome Airbnb Market Analysis.pdf`](Rome%20Airbnb%20Market%20Analysis.pdf).

Because the scripts use sampling in some sections, several files set `set.seed(42)` to make sampled outputs more reproducible.

## License

This project is released under the MIT License. See [`LICENSE`](LICENSE) for details.
