CHANGES:
- This brings the CRAN version up-to-date with recent developments in the package and also fixes deprecation notes raised in the CRAN checks.

## Test environments
* local R installation, R 4.3.2, R 4.6.1, R devel
* win-builder

## R CMD check results

### Local

The note below is acceptable, as this is the result of rate limiting on the r-universe service. I checked the package availability manually.

── R CMD check results ───────────────────────────────────────────── magclass 7.7.1 ────
Duration: 1m 24.2s

❯ checking CRAN incoming feasibility ... [5s/11s] NOTE
  
  Suggests or Enhances not in mainstream repositories:
    lpjmlkit, quitte
  Availability using Additional_repositories specification:
    lpjmlkit   yes   https://pik-piam.r-universe.dev
    quitte     yes   https://pik-piam.r-universe.dev
  
  Found the following (possibly) invalid URLs:
    URL: https://pik-piam.r-universe.dev/builds
      From: README.md
      Status: 403
      Message: Forbidden

