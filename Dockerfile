# Image for the weekly pipeline. Build it with ./deploy.sh, which refuses to
# build from uncommitted code and stamps the image with the commit it contains.
FROM rocker/r-ver:4.6.2

RUN apt-get update \
 && apt-get install -y --no-install-recommends \
      cron \
      libcurl4-openssl-dev \
      libssl-dev \
      libxml2-dev \
 && rm -rf /var/lib/apt/lists/*

WORKDIR /pipeline

# Packages first, exactly as locked in renv.lock, so code changes don't trigger
# a reinstall. Install Linux binaries from the image's own repository ($CRAN)
# rather than the lockfile's Windows-oriented one; versions still come from the lock.
ENV RENV_CONFIG_REPOS_OVERRIDE=${CRAN}
COPY renv.lock .Rprofile DESCRIPTION ./
COPY renv/activate.R renv/settings.json renv/
RUN Rscript -e "renv::restore(prompt = FALSE)"

COPY R/ R/
COPY run_pipeline.R ./
COPY data/icb_cluster.csv data/

ARG PIPELINE_COMMIT=unknown
ENV PIPELINE_COMMIT=${PIPELINE_COMMIT}

COPY crontab ./crontab
RUN chmod 0644 crontab && crontab crontab

# cron starts jobs with an almost empty environment: copy the container's
# (GITHUB_PAT, PIPELINE_COMMIT, TZ) to where cron jobs pick it up.
CMD printenv | grep -v "no_proxy" >> /etc/environment && cron -f -L 15
