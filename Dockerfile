# Start from a version of R matching the one I used (4.6.1)
FROM rocker/r-ver:4.6.1

# Install the system libraries the R packages need
RUN apt-get update -qq && apt-get install -y \
    libssl-dev libcurl4-openssl-dev libxml2-dev libsodium-dev zlib1g-dev

# Install the R packages used in api.R
RUN R -e "install.packages(c('plumber', 'readr', 'tidymodels', 'ranger'))"

# Copy the API file and the data into the image
COPY api.R api.R
COPY Melbourne_housing_FULL.csv Melbourne_housing_FULL.csv

# Open port 8000 so the API can be reached from outside the container
EXPOSE 8000

# When the container starts, run the API on port 8000
ENTRYPOINT ["R", "-e", "pr <- plumber::plumb('api.R'); pr$run(host = '0.0.0.0', port = 8000)"]