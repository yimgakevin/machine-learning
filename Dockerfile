# =============================================================================
# Dockerfile
# Malaria AI Decision System - Production Ready
# =============================================================================

FROM rocker/r-ver:4.3.0

# Installer les dépendances système
RUN apt-get update && apt-get install -y \
    libcurl4-openssl-dev \
    libssl-dev \
    libxml2-dev \
    libgit2-dev \
    libharfbuzz-dev \
    libfribidi-dev \
    libfreetype6-dev \
    libpng-dev \
    libtiff5-dev \
    libjpeg-dev \
    libgdal-dev \
    libgeos-dev \
    libproj-dev \
    libudunits2-dev \
    libsodium-dev \
    pandoc \
    pandoc-citeproc \
    git \
    && rm -rf /var/lib/apt/lists/*

# Créer le répertoire de l'application
RUN mkdir -p /app/malariaAISystem
WORKDIR /app/malariaAISystem

# Copier les fichiers de dépendances
COPY DESCRIPTION NAMESPACE ./
COPY R/ ./R/
COPY inst/ ./inst/
COPY app/ ./app/
COPY man/ ./man/

# Installer les dépendances R
RUN R -e "install.packages('remotes')" && \
    R -e "remotes::install_deps(dependencies = TRUE)"

# Installer le package
RUN R -e "remotes::install_local('.')"

# Créer le répertoire de données
RUN mkdir -p /app/data

# Exposer le port
EXPOSE 3838

# Variables d'environnement
ENV APP_ENV=production
ENV DUCKDB_PATH=/app/data/malaria.duckdb
ENV PYTHON_API_URL=http://python-api:8000
ENV LOG_LEVEL=INFO

# Health check
HEALTHCHECK --interval=30s --timeout=10s --start-period=5s --retries=3 \
    CMD R -e "httr2::request('http://localhost:3838') |> httr2::req_method('GET') |> httr2::req_perform()" || exit 1

# Commande de démarrage
CMD ["R", "-e", "malariaAISystem::run_app(options = list(host = '0.0.0.0', port = 3838))"]
