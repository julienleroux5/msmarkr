## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)

## ----setup, include = FALSE---------------------------------------------------
# arcMS is an optional package for UNIFI API access; not required to build this vignette
if (requireNamespace("arcMS", quietly = TRUE)) library(arcMS)

## ----eval=FALSE---------------------------------------------------------------
# con = create_connection_params(apihosturl = "http://localhost:50034/unifi/v1", identityurl = "http://localhost:50333/identity/connect/token")

## ----eval=FALSE---------------------------------------------------------------
# con = create_connection_params(apihosturl = "https://localhost:48505/unifi/v1", identityurl = "https://localhost:48333/connect/token")

