FROM debian:bookworm-slim

LABEL org.opencontainers.image.source="https://github.com/Creator101-commits/statistical-computing-toolkit"
LABEL org.opencontainers.image.description="statcraft R package and interactive Shiny dashboard"
LABEL org.opencontainers.image.licenses="MIT"

RUN apt-get update -qq \
    && apt-get install -y --no-install-recommends r-base-core r-cran-shiny \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /app
COPY DESCRIPTION NAMESPACE LICENSE .Rbuildignore ./
COPY R/ ./R/
COPY man/ ./man/
COPY tests/ ./tests/
COPY dashboard/ ./dashboard/
COPY results/ ./results/

RUN R CMD INSTALL --no-multiarch . \
    && Rscript tests/core.R

ENV STATCRAFT_RESULTS=/app/results
EXPOSE 3838

CMD ["Rscript", "-e", "shiny::runApp('/app/dashboard', host='0.0.0.0', port=3838)"]
