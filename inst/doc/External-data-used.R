## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")
options(reproducible.verbose = -1)

## ----ledger-------------------------------------------------------------------
library(reproducible)
src <- file.path(tempdir(), "sources")
dir.create(src, showWarnings = FALSE)
writeLines("a,b\n1,2", file.path(src, "table.csv"))
writeLines("x,y\n3,4", file.path(src, "other.csv"))
url1 <- paste0("file://", file.path(src, "table.csv"))
url2 <- paste0("file://", file.path(src, "other.csv"))
inputs <- file.path(tempdir(), "inputs")

clearUrlLog()
tab <- prepInputs(url = url1, targetFile = "table.csv", destinationPath = inputs, fun = NA)

data.table::rbindlist(prepInputsLog(), fill = TRUE)[, c("fn", "url", "targetFile", "destinationPath")]

## ----local--------------------------------------------------------------------
writeLines("id\n1", file.path(inputs, "byHand.csv"))
clearUrlLog()
byHand <- prepInputs(targetFile = "byHand.csv", destinationPath = inputs, fun = NA)
led <- data.table::rbindlist(prepInputsLog(), fill = TRUE)
led[, c("fn", "url")]
led[!startsWith(url, "local:")] # only the remote sources

## ----cache--------------------------------------------------------------------
options(reproducible.cachePath = file.path(tempdir(), "cache"))
getTables <- function(u1, u2, dp) {
  list(prepInputs(url = u1, targetFile = "table.csv", destinationPath = dp, fun = NA),
       prepInputs(url = u2, targetFile = "other.csv", destinationPath = dp, fun = NA))
}

clearUrlLog()
out <- Cache(getTables(url1, url2, inputs)) # computed
clearUrlLog()
out <- Cache(getTables(url1, url2, inputs)) # a cache hit: nothing runs, the urls are replayed
data.table::rbindlist(prepInputsLog(), fill = TRUE)[, c("fn", "url", "targetFile", "cacheId")]

## ----urlLog-------------------------------------------------------------------
urlLog(getOption("reproducible.cachePath"),
       which = c("function", "url", "targetFile", "destinationPath"))

## ----spades, eval = FALSE-----------------------------------------------------
# sim <- SpaDES.core::simInitAndSpades(...)
# urlLog(sim, which = c("module", "event", "url", "targetFile", "destinationPath"))

## ----other--------------------------------------------------------------------
getStation <- function(id) {
  u <- paste0("https://example.com/stations/", id, ".csv")
  logUrlAccess(u, targetFile = paste0(id, ".csv"))
  # download.file(u, ...) would go here
  data.frame(id = id)
}
clearUrlLog()
st <- getStation("A1")
data.table::rbindlist(prepInputsLog(), fill = TRUE)[, c("fn", "url")]

## ----copyList-----------------------------------------------------------------
## from the cache; for one session, data.table::rbindlist(prepInputsLog(), fill = TRUE)
led <- urlLog(getOption("reproducible.cachePath"),
              which = c("url", "targetFile", "destinationPath"))
led <- led[!is.na(targetFile) & !is.na(destinationPath)]
unique(file.path(led$destinationPath, led$targetFile))

## ----trace, eval = FALSE------------------------------------------------------
# used <- filesUsedTrace("run.R", folders = c("inputs", "cache"))

