pkgname <- "msmarkr"
source(file.path(R.home("share"), "R", "examples-header.R"))
options(warn = 1)
library('msmarkr')

base::assign(".oldSearch", base::search(), pos = 'CheckExEnv')
base::assign(".old_wd", base::getwd(), pos = 'CheckExEnv')
cleanEx()
nameEx("store_unifi_api_token")
### * store_unifi_api_token

flush(stderr()); flush(stdout())

### Name: store_unifi_api_token
### Title: Save the API token in the '.Renviron' file for repeated use
### Aliases: store_unifi_api_token

### ** Examples


## Not run: 
##D unifi_api_token("111111abc", install = TRUE)
##D # First time, reload your environment so you can use the key without restarting R.
##D readRenviron("~/.Renviron")
##D # You can check it with:
##D Sys.getenv("UNIFI_API_TOKEN")
## End(Not run)

## Not run: 
##D # If you need to overwrite an existing key:
##D unifi_api_token("111111abc", overwrite = TRUE, install = TRUE)
##D # First time, relead your environment so you can use the key without restarting R.
##D readRenviron("~/.Renviron")
##D # You can check it with:
##D Sys.getenv("UNIFI_API_TOKEN")
## End(Not run)



### * <FOOTER>
###
cleanEx()
options(digits = 7L)
base::cat("Time elapsed: ", proc.time() - base::get("ptime", pos = 'CheckExEnv'),"\n")
grDevices::dev.off()
###
### Local variables: ***
### mode: outline-minor ***
### outline-regexp: "\\(> \\)?### [*]+" ***
### End: ***
quit('no')
