# Fill rules: what the model tables filled where a covariate was missing, as hsaCEtool's
# `<model>_fill.csv` gives them (columns `layer`, `value`, `indicator`, in the order they are
# applied). hsaCEtool's layer stacks (modelLand) leave those cells missing, e.g. time since fire
# where there was no fire, so they are filled here the same way before a map is made.

# the name of the 0/1 layer for an indicator term, as make_pde() reads it: `_end` (or `_start`)
# dropped, e.g. "forest_age_90_na" for "forest_age_90_end_na"
fillIndicatorLayer <- function(indicator) {
  sub("_(end|start)_na$", "_na", indicator)
}

# `land` (a named list of SpatRasters, as modelLand, or one multi-layer SpatRaster) with the fill
# rules applied, row by row: where the row's `layer` is missing, its `indicator` layer (if any) is
# 1 and 0 elsewhere, then the layer gets `value`. Only cells where the landscape has data are
# filled (cells where a layer no rule fills has a value); if every layer has a rule, all cells.
# Rows for layers `land` lacks are skipped (checkModelLayers() names any a model needs). Returns
# the same class as `land`. `fill` NULL or with no rows returns `land` as it is
applyModelFill <- function(land, fill) {

  if (is.null(fill) || !nrow(fill)) return(land)

  miss <- setdiff(c("layer", "value", "indicator"), names(fill))
  if (length(miss)) {
    stop("The fill rules (covarFill) lack column(s): ", paste(miss, collapse = ", "), call. = FALSE)
  }

  isRast <- inherits(land, "SpatRaster")
  if (isRast) land <- setNames(as.list(land), names(land))

  others <- setdiff(names(land), fill$layer)
  hasData <- if (length(others)) {
    !terra::allNA(terra::rast(unname(land[others])))
  }

  for (i in seq_len(nrow(fill))) {
    nm <- fill$layer[[i]]
    if (!nm %in% names(land)) next

    r <- land[[nm]]
    gap <- is.na(r)
    if (!is.null(hasData)) gap <- gap & hasData

    ind <- fill$indicator[[i]]
    if (!is.na(ind) && nzchar(ind)) {
      flag <- terra::ifel(gap, 1, 0)
      if (!is.null(hasData)) flag <- terra::mask(flag, hasData, maskvalues = c(0, NA))
      land[[fillIndicatorLayer(ind)]] <- setNames(flag, fillIndicatorLayer(ind))
    }

    land[[nm]] <- setNames(terra::ifel(gap, as.numeric(fill$value[[i]]), r), nm)
  }

  if (isRast) {
    out <- terra::rast(unname(land))
    names(out) <- names(land)
    return(out)
  }
  land
}

# modelLand (a named list of layers) with the model's fill rules (`fill`, sim$covarFill) applied; see
# applyModelFill(). Without fill rules, modelLand as it is; if the models read a time since
# disturbance (`layers`, names starting with ts_ or timeSince), with a warning: where there was no
# disturbance it stays missing, and a missing term counts as 0, i.e. a disturbance this year
fillModelLand <- function(modelLand, fill, layers = character()) {
  if (is.null(fill)) {
    ts <- grep("^(ts_|timeSince)", layers, value = TRUE)
    if (length(ts)) {
      warning("No fill rules for the model (covarFill, hsaCEtool's <model>_fill.csv): ",
              paste(ts, collapse = ", "), " stay missing where there was no disturbance, which",
              " then counts as one this year (caribou_SSUD issue #31).", call. = FALSE)
    }
    return(modelLand)
  }
  applyModelFill(modelLand, fill)
}

# a table of the model's zip (hsaCEtool's `<model><suffix>`, e.g. "_fill.csv"), or NULL if the zip
# does not exist or has none (models fit before hsaCEtool wrote it)
readZipTable <- function(zip, model, suffix) {

  file <- paste0(model, suffix)

  if (!file.exists(zip)) return(NULL)
  inZip <- utils::unzip(zip, list = TRUE)$Name
  if (!file %in% basename(inZip)) return(NULL)

  dir <- tempfile("modelTable")
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  utils::unzip(zip, files = inZip[basename(inZip) == file][1], exdir = dir, junkpaths = TRUE)

  data.table::fread(file.path(dir, file))
}
