# conflicttext

This package contains R functions for collecting conflict and humanitarian text data from multiple sources including ReliefWeb and the Uppsala Conflict Data Program (UCDP) Encyclopedia.

## Installation

You can install the development version from GitHub:

```r
# install.packages("remotes")
remotes::install_github("guyschvitz/conflicttext")
```

## Usage

### ReliefWeb Articles

Retrieve articles from ReliefWeb by theme and optionally filter by country:

```r
library(conflicttext)

# Get all Mine Action articles
articles <- getReliefWebArticles(
  appname = "myapp",
  theme = "Mine Action"
)

# Get articles for a specific country and date range
syria_articles <- getReliefWebArticles(
  appname = "myapp",
  theme = "Mine Action",
  country = "Syria",
  date.from = as.Date("2024-01-01")
)
```

### UCDP Encyclopedia

Retrieve encyclopedia entries from UCDP:

```r
# Get country entry
cameroon <- getUcdpEncyclopediaContent(
  id = 471,
  endpoint = "country"
)

# Get actor entry
actor <- getUcdpEncyclopediaContent(
  id = 83,
  endpoint = "actor"
)
```

### Helper Functions

```r
# Get list of ReliefWeb countries
countries <- getReliefWebCountries(appname = "myapp")

# Get UCDP country IDs (non-microstates active since 1989)
country_ids <- getUcdpCountryIds()
```

## API Credentials

### ReliefWeb

You need an `appname` parameter for ReliefWeb API requests. Use your domain name or app name (e.g., "myproject.com" or "research_project").
For more information: See: https://reliefweb.int/help/api 

### UCDP

No credentials required for UCDP Encyclopedia API.

## Features

- Automatic pagination handling for large datasets
- Robust error handling and progress messages
- Rich metadata extraction for vector database integration
- Designed for RAG (Retrieval Augmented Generation) applications

## License

MIT
