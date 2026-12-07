# National estimates of harm from A&E admission delays

Weekly pipeline behind the [A&E delay impacts dashboard](https://apps-nhs.shinyapps.io/estimated_ae_delay_impacts/).
It reads NHS England's monthly A&E statistics, estimates delay-related deaths and
excess bed use from the number of patients who waited more than 4 hours from
decision to admit, and publishes the result to `data/ae_impacts.csv` in this
repository, which the dashboard reads.

Effect sizes come from Howlett et al., *Emergency Medicine Journal*
([doi:10.1136/emermed-2025-214983](https://doi.org/10.1136/emermed-2025-214983)).

## How it runs

```
run_pipeline.R          entry point
R/scrape.R              1. fetch NHS England CSVs and ODS lookups, tidy them
R/estimate.R            2. estimate impacts and classify trends (effect sizes at the top)
R/publish.R             3. commit outputs to GitHub
R/provenance.R          run metadata: commit, sources, output checksum, constants
R/ods.R, R/recodes.R    ODS API helpers and display names
data/icb_cluster.csv    ICB -> cluster lookup (input)
data/ae_impacts*.{csv,json}  published outputs; written only by --publish
scratch/                exploratory scripts, not part of the pipeline
```

A run writes `output/ae_impacts.csv` and `output/ae_impacts_meta.json` (not
tracked by git). Only `--publish` changes what the dashboard shows. It commits
both files to `data/` on GitHub in a single commit, whose message names the
pipeline commit that produced them. It refuses to publish from uncommitted code.

`data/ae_impacts_meta.json` records, for every published dataset, the pipeline
commit, when the sources were fetched, the output's MD5 checksum and the
effect-size constants used.

## Running locally

Packages are managed with [renv](https://rstudio.github.io/renv/) on R 4.6.2.
Only the packages listed in `DESCRIPTION` are locked.

```r
renv::restore()                       # once, in this folder
```

```sh
Rscript run_pipeline.R                # fetch, estimate, write output/
Rscript run_pipeline.R --use-cache    # re-estimate from the last fetch, offline
```

Sourcing `run_pipeline.R` in RStudio does the same as the first command and
leaves `ae_data_sum` and `ae_impacts` in the session. Scripts in `scratch/` may
need packages that aren't locked (e.g. ggplot2, sf); install them with
`renv::install()` and don't add them to `DESCRIPTION`.

## Deploying

The pipeline runs in Docker on the analytics server, every Thursday at 13:00
(UTC unless `TZ` is set in `docker-compose.yml`). The image contains the code
and the locked packages, so **pushing to GitHub doesn't change what runs:
redeploy after merging**.

On the server, in a clone of this repository:

```sh
git fetch
git checkout <commit-or-tag>    # normally origin/main
./deploy.sh
```

`deploy.sh` refuses to build from uncommitted code, stamps the image with the
commit (`PIPELINE_COMMIT`), and restarts the container. The container needs a
GitHub token with contents write access to this repository in `GITHUB_PAT`.
Put it in a `.env` file next to `docker-compose.yml` (ignored by git) or export it.

To check a deployment without publishing:

```sh
docker compose exec estimate Rscript run_pipeline.R
docker compose logs estimate
```

To check what produced the live data, compare `pipeline_commit` in
[`data/ae_impacts_meta.json`](data/ae_impacts_meta.json) with `git log`.
