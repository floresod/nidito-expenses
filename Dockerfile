FROM rocker/shiny:latest

# System dependencies (safe defaults for most Shiny apps)
RUN apt-get update && apt-get install -y \
    libcurl4-openssl-dev \
    libssl-dev \
    libxml2-dev \
    libfontconfig1-dev \
    libfreetype6-dev \
    && rm -rf /var/lib/apt/lists/*

# Install renv
RUN R -e "install.packages('renv', repos='https://cloud.r-project.org')"

# Copy project into container
COPY . /app
WORKDIR /app

# Restore R environment from renv.lock
RUN R -e "renv::restore(prompt = FALSE)"

# IMPORTANT: ShinyProxy expects apps to run on 3838
EXPOSE 3838

# Run the app
CMD ["R", "-e", "shiny::runApp('/app', host='0.0.0.0', port=3838)"]
