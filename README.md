# conflicttext

This package provides R functions to collect conflict and humanitarian text data from multiple sources such as ReliefWeb and the Uppsala Conflict Data Program (UCDP) Encyclopedia.

## Installation

To install the development version from GitHub, use:

```r
# If the remotes package isn't installed:
install.packages("remotes")
remotes::install_github("guyschvitz/conflicttext")
```

## Usage

Load the package and see some example workflows below:

### Fetching ReliefWeb Articles

Retrieve articles by theme, optionally filtering by country and date:

```r
library(conflicttext)

# Get all Mine Action articles
articles <- getReliefWebArticles(
  appname = "myapp",
  theme = "Mine Action"
)

# Get articles for Syria, within a specific date range
syria_articles <- getReliefWebArticles(
  appname = "myapp",
  theme = "Mine Action",
  country = "Syria",
  date.from = as.Date("2024-01-01")
)
```

### Fetching UCDP Encyclopedia Entries

Retrieve entries for countries or actors:

```r
# Get a country entry (e.g., Cameroon)
cameroon <- getUcdpEncyclopediaContent(
  id = 471,
  endpoint = "country"
)

# Get an actor entry
actor <- getUcdpEncyclopediaContent(
  id = 83,
  endpoint = "actor"
)
```

### Helper Functions

Additional helpful functions include:

```r
# List ReliefWeb countries
countries <- getReliefWebCountries(appname = "myapp")

# Get UCDP country IDs (non-microstates active since 1989)
country_ids <- getUcdpCountryIds()
```

## API Credentials

- **ReliefWeb:** The `appname` parameter is required for API access. Use a valid application or domain name (e.g., "myproject.com").
  - Learn more: [ReliefWeb API Help](https://reliefweb.int/help/api)
- **UCDP:** No credentials needed for encyclopedia API.

## Features

- Automatic handling of paginated requests for large datasets
- Robust error handling and progress reporting
- Detailed metadata extraction for vector database / machine learning tasks
- Designed for Retrieval Augmented Generation (RAG) workflows

## License

MIT
