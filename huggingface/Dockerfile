# syntax=docker/dockerfile:1
# Dockerfile for a Hugging Face Docker Space running the ensemble explorer.
#
# The Space holds only this file and huggingface/README.md (copied to the root
# of the Space). At build time the code is cloned from the private GitHub repo,
# using a read-only token stored as the Space secret GITHUB_TOKEN.
# To deploy new code: push to GitHub, then Space settings -> "Factory rebuild".
# See "Deploying to Hugging Face" in the project README.

FROM rocker/r-ver:4.6.1

# System libraries: ecCodes (grib_filter, used by the ingest), spatial libraries
# for sf/terra, and git to fetch the code
RUN apt-get update && apt-get install -y --no-install-recommends \
      libeccodes-tools git tzdata \
      libgdal-dev libgeos-dev libproj-dev libudunits2-dev libsqlite3-dev \
      libpng-dev libcurl4-openssl-dev libssl-dev libxml2-dev \
    && rm -rf /var/lib/apt/lists/*

# Hugging Face runs the container as uid 1000; the Ubuntu base may already
# have a user with that id
RUN (userdel -r ubuntu 2>/dev/null || true) && useradd -m -u 1000 user

# Code from GitHub. The token is only available during this step, and .git
# (whose config would contain it) is removed in the same layer.
ARG REPO=github.com/janverkade/ensemble-explorer.git
RUN --mount=type=secret,id=GITHUB_TOKEN,mode=0444,required=true \
    git clone --depth 1 \
      "https://x-access-token:$(cat /run/secrets/GITHUB_TOKEN)@${REPO}" /home/user/app \
    && rm -rf /home/user/app/.git

# R packages from renv.lock, as prebuilt Linux binaries from Posit Package
# Manager, into the system library. .Rprofile (which activates renv) is removed
# first, so neither the restore nor the app uses the project's renv library.
RUN . /etc/os-release \
    && export RENV_CONFIG_REPOS_OVERRIDE="https://packagemanager.posit.co/cran/__linux__/${VERSION_CODENAME}/latest" \
    && cd /home/user/app \
    && rm -f .Rprofile \
    && R -q -e 'install.packages("renv")' \
    && R -q -e 'renv::restore(lockfile = "renv.lock", library = .libPaths()[1], prompt = FALSE)' \
    && mkdir -p data \
    && chown -R user:user /home/user/app

USER user
ENV HOME=/home/user
WORKDIR /home/user/app
EXPOSE 7860

# With Hugging Face persistent storage enabled, /data is mounted and writable:
# keep the database there so stored runs survive restarts. Otherwise use
# ./data inside the container (emptied on every restart).
CMD ["sh", "-c", "if [ -w /data ]; then export ENSEMBLE_DATA_DIR=/data/ensemble-explorer; fi; exec R -q -e \"shiny::runApp('app', host = '0.0.0.0', port = 7860, launch.browser = FALSE)\""]
