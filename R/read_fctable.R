# harpIO internal function to read data from FCTABLE sqlite files. Called by
# read_point_forecast.

read_fctable <- function(
  db_files,
  dttm,
  lead_time           = NULL,
  stations            = NULL,
  members             = NULL,
  valid_dttm          = NULL,
  param               = NULL, # Passed as a parsed harp parameter
  get_latlon          = FALSE,
  force_param_name    = FALSE,
  use_dttm            = TRUE,
  meta_only           = FALSE,
  complete_cases      = FALSE,
  ...
) {

  if (is.null(param)) {
    param <- list(level_type = NA_character_)
  }

  level_col <- NULL
  if (!is.na(param$level_type) && is_temp(param) && !force_param_name) {
    level_col <- switch(
      param$level_type,
      "pressure" = "p",
      "model"    = "ml",
      "height"   = "z"
    )
  }


  fcst_out   <- list()
  list_count <- 0

  read_members <- TRUE

  for (db_file in db_files) {

    message("Reading: ", db_file)

    fcst_db   <- DBI::dbConnect(RSQLite::SQLite(), db_file, flags = RSQLite::SQLITE_RO, synchronous = NULL)

    fcst_cols <- DBI::dbListFields(fcst_db, "FC")

    # Do not try to read members if there are only deterministic columns
    if (length(grep("_mbr[[:digit:]]{3}", fcst_cols)) < 1) {
      read_members <- FALSE
    }

    meta_cols <- intersect(
      c("SID", "fcdate", "fcst_dttm", "leadtime", "lead_time", "validdate", "valid_dttm"),
      fcst_cols
    )
    if (is.element("parameter", fcst_cols)) {
      meta_cols <- c(meta_cols, "parameter")
    }
    if (is.element("units", fcst_cols)) {
      meta_cols <- c(meta_cols, "units")
    }
    if (is.element("lat", fcst_cols)) {
      meta_cols <- c(meta_cols, "lat")
    }
    if (is.element("lon", fcst_cols)) {
      meta_cols <- c(meta_cols, "lon")
    }
    if (is.element("model_elevation", fcst_cols)) {
      meta_cols <- c(meta_cols, "model_elevation")
    }

    if (!is.null(level_col)) {
      if (is.element(level_col, fcst_cols)) {
        meta_cols <- c(meta_cols, level_col)
      }
    }
    data_cols <- setdiff(fcst_cols, meta_cols)
    fcst_lead <- intersect(c("lead_time", "leadtime"), fcst_cols)
    fcst_dttm <- intersect(c("fcst_dttm", "fcdate"), fcst_cols)

    list_count <- list_count + 1

    if (use_dttm) {
      fcst <- dplyr::tbl(fcst_db, "FC") %>%
        dplyr::filter(.data[[fcst_dttm]] %in% dttm)
    } else {
      start_dttm <- min(dttm)
      end_dttm <- max(dttm)
      fcst <- dplyr::tbl(fcst_db, "FC") %>%
        dplyr::filter(dplyr::between(.data[[fcst_dttm]], start_dttm, end_dttm))
    }

    if (!is.null(valid_dttm)) {
      vdttm <- harpCore::as_unixtime(valid_dttm)
      fcst  <- dplyr::filter(fcst, .data[["valid_dttm"]] %in% vdttm)
    }

    if (!is.null(lead_time)) {
      lt_unit <- get_lead_units(fcst)
      lt <- harpCore::extract_numeric(
        harpCore::from_seconds(lead_time, lt_unit)
      )
      fcst <- dplyr::filter(fcst, .data[[fcst_lead]] %in% lt)
    }

    if (!is.null(stations)) {
      fcst <- dplyr::filter(fcst, .data[["SID"]] %in% stations)
    }

    if (!is.null(level_col) && param$level != -999) {
      vertical_level <- param$level
      fcst           <- dplyr::filter(fcst, .data[[level_col]] == vertical_level)
    }

    if (read_members && !is.null(members)) {

      if (is.list(members)) {
        col_members <- purrr::map2(
          names(members),
          members,
          ~ paste(.x, formatC(.y, width = 3, flag = "0"), sep = "_mbr")
        ) %>%
          unlist()
      } else {
        col_members <- paste0("mbr", formatC(members, width = 3, flag = "0"))
        col_members <- fcst_cols[grep(paste(col_members, collapse = "|"), fcst_cols)]
      }

      col_names <- rlang::syms(c(meta_cols, col_members))
      fcst      <- dplyr::select(fcst, !!! col_names)
      data_cols <- col_members

    }

    if (!get_latlon) {
      wanted_cols <- colnames(fcst)[!colnames(fcst) %in% c("lat", "lon")]
      fcst        <- dplyr::select_at(fcst, wanted_cols)
      meta_cols   <- setdiff(meta_cols, c("lat", "lon"))
    }

    if (complete_cases) {
      fcst_col_regex <- "_mbr[[:digit:]]{3}|_det$"
      fcst           <- dplyr::filter(
        fcst,
        dplyr::if_all(dplyr::matches(fcst_col_regex), ~!is.na(.x))
      )
    }

    if (meta_only) {
      fcst <- dplyr::select(fcst, dplyr::any_of(meta_cols))
    }


    fcst_out[[list_count]] <- dplyr::collect(fcst, n = Inf)

    DBI::dbDisconnect(fcst_db)

    # Should this be in read_point_forecast instead?
    if (!is.element("units", meta_cols)) {
      fcst_out[[list_count]] <- fcst_out[[list_count]] %>%
        dplyr::mutate(units = guess_units(fcst_out[[list_count]], param))
      meta_cols              <- c(meta_cols, "units")
      fcst_out[[list_count]] <- fcst_out[[list_count]][c(meta_cols, data_cols)]
    }

  }

  fcst_out <- dplyr::bind_rows(fcst_out)

  # Get the column names consistent after reading old style data
  fix_cols <- c(
    "lead_time"  = "leadtime",
    "fcst_dttm"  = "fcdate",
    "valid_dttm" = "validdate"
  )

  for (i in 1:length(fix_cols)) {
    colnames(fcst_out)[colnames(fcst_out) == fix_cols[i]] <- names(fix_cols)[i]
  }

  # Make the forecast data the last columns
  fcst_cols <- union(
    grep("[[:graph:]]+_mbr[[:digit:]]+$", colnames(fcst_out), value = TRUE),
    grep("[[:graph:]]+_det$", colnames(fcst_out), value = TRUE)
  )
  other_cols <- sort(
    intersect(
      grep("[[:graph:]]+_mbr[[:digit:]]+$", colnames(fcst_out), invert = TRUE, value = TRUE),
      grep("[[:graph:]]+_det$", colnames(fcst_out), invert = TRUE, value = TRUE)
    )
  )

  list(
    fcst = fcst_out[c(other_cols, fcst_cols)],
    lead_unit = get_lead_units(fcst_out),
    lead_has_zero = any(as.logical(fcst_out[[fcst_lead]]))
  )

}
