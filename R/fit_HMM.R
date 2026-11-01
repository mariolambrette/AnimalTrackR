#' Fit a HMM to classify behavioural state of AnimalTrackR detections
#'
#' @description
#' Fits a hidden Markov model (HMM; Michelot et al. 2016, moveHMM) to the
#' positions in one or more AnimalTrackR detection files, using step length
#' (pixels between successive positions) and turning angle, and assigns each
#' detection a behavioural state. With the default two states, state 1 is the
#' slower ("inactive") state and state 2 the faster ("active") state.
#'
#' All files passed in one call share a single model (the same state
#' parameters). This lets you choose what "active" is relative to:
#' \itemize{
#'   \item one call per detection file: states relative to that recording;
#'   \item one call per individual (all its recordings): states relative to
#'     that individual;
#'   \item one call with every file: a single definition of each state for
#'     the whole dataset.
#' }
#' Each recording is kept as a separate track, so no steps are measured
#' between the end of one recording and the start of the next.
#'
#' @details
#' **Sampling.** Each file is resampled to a regular time grid at (close to)
#' `state_fps` positions per second, using that file's own video frame rate,
#' so files recorded at different frame rates can be fitted together. The grid
#' is a whole multiple of the spacing at which detections were recorded; if
#' `state_fps` cannot be matched exactly, the nearest achievable rate is used
#' and reported (see `effective_fps` in the output). `state_fps` cannot exceed
#' the rate at which detections were recorded.
#'
#' **Missed detections.** Frames on the grid with no detection are kept as
#' missing positions rather than dropped or interpolated. No step or angle is
#' measured across them, and moveHMM treats them as missing observations: the
#' state sequence continues through the gap, informed only by the
#' surrounding data. Proportions of time in each state (`state_summary`) are
#' calculated over samples with a measured step only.
#'
#' **Stationary samples.** Steps of exactly zero are kept and modelled with a
#' zero-inflated gamma step-length distribution (moveHMM's zero-mass
#' parameter) rather than removed.
#'
#' **Starting values.** Initial step-length (gamma mean and SD) and
#' turning-angle (von Mises mean and concentration) parameters for each state
#' are estimated from the steps falling between successive values of
#' `threshold`. After fitting, states are numbered in order of increasing
#' mean step length, so state numbers do not depend on the starting values.
#'
#' @param detections Path(s) to AnimalTrackR detection file(s): a character
#'  vector or list of paths. All files are fitted with one shared model.
#' @param state_fps Positions per second at which states are classified
#'  (default 3). Lower values smooth out small, fast movements.
#' @param overwrite T/F. If FALSE (default) and `state_col` already exists in a
#'  detection file, nothing is fitted and a warning is given.
#' @param threshold Numeric. Step length(s), in pixels per sample, used to
#'  split steps into groups for the starting values: one value for two
#'  states, `n_states - 1` increasing values otherwise.
#' @param state_col Name of the column for the states (default "State").
#' @param n_states Number of behavioural states (default 2).
#' @param save T/F. If TRUE, the detection files are overwritten with a copy
#'  that includes `state_col`. Default FALSE: nothing is written to disk.
#'
#' @returns A list with:
#' \describe{
#'   \item{detection}{A list of data frames, one per detection file, with the
#'     state of every detection in `state_col` (each detection takes the
#'     state of the most recent sample on the grid).}
#'   \item{states}{The resampled data the model was fitted to: file `ID`,
#'     `Frame`, `x`, `y`, `observed` (FALSE where the detection was missed),
#'     `step`, `angle` and `State`.}
#'   \item{state_summary}{Per file: samples, samples with a measured step,
#'     and the proportion of those in each state.}
#'   \item{effective_fps}{Per file: video frame rate, detection spacing and
#'     the sampling rate actually used.}
#'   \item{model}{The fitted `moveHMM` model.}
#' }
#'
#' @references Michelot, T., Langrock, R. & Patterson, T.A. (2016) moveHMM: an
#'  R package for the statistical modelling of animal movement data using
#'  hidden Markov models. Methods in Ecology and Evolution, 7, 1308-1315.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' files <- list.files("Detections", pattern = "\\.csv$", full.names = TRUE)
#'
#' # One model for the whole dataset
#' res <- fit_HMM(files, state_fps = 3)
#' res$state_summary
#'
#' # One model per recording, saving the states into each file
#' for (f in files) fit_HMM(f, state_fps = 3, save = TRUE)
#' }
#'
#' @import magrittr
#' @import moveHMM
#' @importFrom dplyr filter pull mutate
#' @importFrom plyr ldply
#' @importFrom tidyr fill
#' @importFrom stats sd
#' @importFrom utils write.csv
#' @importFrom rlang .data :=
fit_HMM <- function(detections, state_fps = 3, overwrite = FALSE, threshold = 100,
                    state_col = "State", n_states = 2, save = FALSE) {

  # 1. Check inputs and read the detection files ----
  paths <- unlist(detections)
  if (!is.character(paths) || length(paths) == 0) {
    stop("`detections` must be one or more paths to detection files.")
  }
  if (!is.numeric(state_fps) || length(state_fps) != 1 || state_fps <= 0) {
    stop("`state_fps` must be a single positive number.")
  }
  if (!is.numeric(n_states) || length(n_states) != 1 || n_states < 2 ||
      n_states != round(n_states)) {
    stop("`n_states` must be a whole number of at least 2.")
  }
  threshold <- sort(as.numeric(threshold))
  if (length(threshold) != n_states - 1 || any(!is.finite(threshold)) || any(threshold <= 0)) {
    stop("`threshold` must be ", n_states - 1, " positive value(s) for ", n_states, " states.")
  }

  ids <- make.unique(tools::file_path_sans_ext(basename(paths)))
  dets <- lapply(paths, .read_detections)
  names(dets) <- ids
  dets <- lapply(dets, as.data.frame)

  if (any(vapply(dets, function(d) state_col %in% colnames(d), logical(1)))) {
    if (!overwrite) {
      warning(
        "Supplied `state_col` already exists. ",
        "To overwrite the column set the `overwrite` parameter to TRUE.", call. = FALSE)
      return(invisible(NULL))
    }
    dets <- lapply(dets, function(d) d[, setdiff(colnames(d), state_col), drop = FALSE])
  }

  # 2. Resample each file to a regular grid, keeping missed detections ----
  grids <- lapply(ids, function(id) .hmm_grid(dets[[id]], id, state_fps))
  rates <- do.call(rbind, lapply(grids, attr, "rates"))
  grid <- do.call(rbind, grids)
  if (any(rates$effective_fps != state_fps)) {
    message("Sampling at ", paste(unique(round(rates$effective_fps, 2)), collapse = ", "),
            " positions per second (requested ", state_fps, "); see `effective_fps`.")
  }

  # 3. Steps and turning angles (no step is measured across a missed sample) ----
  hmm_data <- moveHMM::prepData(
    trackData = data.frame(ID = grid$ID, x = grid$x, y = grid$y),
    type = "UTM", coordNames = c("x", "y")
  )
  grid$step <- hmm_data$step
  grid$angle <- hmm_data$angle
  steps <- hmm_data$step[!is.na(hmm_data$step)]
  if (length(steps) < 10 * n_states) stop("Too few measured steps to fit the model.")

  # 4. Starting values from the steps between successive thresholds ----
  zero_inflation <- any(steps == 0)
  breaks <- c(-Inf, threshold, Inf)
  grp <- cut(hmm_data$step, breaks, right = FALSE)
  par0 <- lapply(levels(grp), function(g) {
    s <- hmm_data$step[!is.na(grp) & grp == g]
    a <- hmm_data$angle[!is.na(grp) & grp == g & !is.na(hmm_data$angle)]
    pos <- s[s > 0]
    if (length(pos) < 2 || stats::sd(pos) == 0) {
      stop("Too few steps between the thresholds (", g, ") to estimate starting values. ",
           "Try different `threshold` value(s).", call. = FALSE)
    }
    c(mu = mean(pos), sd = stats::sd(pos),
      zm = min(max(mean(s == 0), 1e-3), 0.99),
      a_mu = if (length(a) > 0) atan2(mean(sin(a)), mean(cos(a))) else 0,
      a_k = .vm_kappa(a))
  })
  par0 <- do.call(rbind, par0)
  step_par0 <- c(par0[, "mu"], par0[, "sd"], if (zero_inflation) par0[, "zm"])
  angle_par0 <- c(par0[, "a_mu"], par0[, "a_k"])

  # 5. Fit the HMM ----
  mod <- moveHMM::fitHMM(
    data = hmm_data,
    nbStates = n_states,
    stepPar0 = step_par0,
    anglePar0 = angle_par0,
    formula = ~1,
    stepDist = "gamma",
    angleDist = "vm"
  )

  # 6. Decode states and number them from slowest to fastest ----
  state_order <- order(mod$mle$stepPar[1, ])
  grid[[state_col]] <- match(moveHMM::viterbi(mod), state_order)

  # 7. Give every original detection the state of the latest grid sample ----
  out <- lapply(ids, function(id) {
    d <- dets[[id]]
    g <- grid[grid$ID == id, ]
    idx <- findInterval(d$Frame, g$Frame)
    d[[state_col]] <- ifelse(idx > 0, g[[state_col]][pmax(idx, 1)], NA)
    d
  })
  names(out) <- ids

  # 8. Summary of time in each state (samples with a measured step) ----
  summary <- do.call(rbind, lapply(ids, function(id) {
    g <- grid[grid$ID == id, ]
    st <- g[[state_col]][!is.na(g$step)]
    props <- vapply(seq_len(n_states), function(k) mean(st == k), numeric(1))
    data.frame(ID = id, samples = nrow(g), samples_with_step = length(st),
               t(stats::setNames(props, paste0("prop_state_", seq_len(n_states)))))
  }))

  # 9. Optionally save the states into the detection files ----
  if (save) {
    for (i in seq_along(ids)) write.csv(out[[i]], file = paths[[i]], row.names = FALSE)
  }

  list(detection = out, states = grid, state_summary = summary,
       effective_fps = rates, model = mod)
}


#' INTERNAL Resample one detection file to a regular grid of frames
#'
#' Positions on grid frames without a detection are NA (missed detections).
#'
#' @param d Detections data frame (one recording)
#' @param id Identifier for the recording
#' @param state_fps Requested samples per second
#' @returns Data frame with ID, Frame, x, y, observed; attribute "rates"
#' @noRd
.hmm_grid <- function(d, id, state_fps) {
  d <- d[order(d$Frame), ]
  d <- d[!duplicated(d$Frame), ]
  if (nrow(d) < 3) stop("Detection file ", id, " has fewer than 3 detections.")
  video_fps <- .calc_dets_frame_rate(d$Frame, d$Timestamp)
  gaps <- diff(d$Frame)
  det_stride <- as.numeric(names(which.max(table(gaps))))
  det_rate <- video_fps / det_stride
  if (state_fps > det_rate * 1.01) {
    warning("`state_fps` (", state_fps, ") is higher than the rate at which detections ",
            "were recorded in ", id, " (", round(det_rate, 2), " per second); using ",
            round(det_rate, 2), ".", call. = FALSE)
  }
  k <- max(1, round(det_rate / state_fps))
  frames <- seq(min(d$Frame), max(d$Frame), by = k * det_stride)
  m <- match(frames, d$Frame)
  g <- data.frame(ID = id, Frame = frames, x = d$xc[m], y = d$yc[m], observed = !is.na(m))
  attr(g, "rates") <- data.frame(ID = id, video_fps = video_fps,
                                 detection_spacing_frames = det_stride,
                                 effective_fps = video_fps / (k * det_stride))
  g
}


#' INTERNAL Starting value for a von Mises concentration from angles
#' (approximate inverse of the mean resultant length; Best & Fisher 1981)
#' @noRd
.vm_kappa <- function(a) {
  a <- a[!is.na(a)]
  if (length(a) < 2) return(1)
  r <- sqrt(mean(cos(a))^2 + mean(sin(a))^2)
  k <- if (r < 0.53) 2 * r + r^3 + 5 * r^5 / 6 else if (r < 0.85) -0.4 + 1.39 * r + 0.43 / (1 - r) else
    1 / (r^3 - 4 * r^2 + 3 * r)
  min(max(k, 0.1), 50)
}



#' Calculate the frame rate of a detections file
#'
#' @param detections Either a file path to an AnimalTrackR detection file or a dataframe of AnimalTrackR detections in the same format as the csv files.
#'
#' @returns the FPS of recorded detections in the provided detection file
#' @export
#'
#' @examples
#' \dontrun{
#' # From file
#' get_detection_fps("Detections/test_detections.csv")
#'
#' # From dataframe
#' detections <- data.table::fread("Detections/test_detections.csv")
#' get_detections_fps(detections)
#' }
get_detections_fps <- function(detections) {

  if (is.character(detections)) {

    if (file.exists(detections)) {
      detections <- .read_detections(detections)
    } else {
      stop("`detections` must be a path an AnimalTrackR detection file or a dataframe of detections in the same format")
    }

  } else if (!is.data.frame(detections)) {
    stop("`detections` must be a path an AnimalTrackR detection file or a dataframe of detections in the same format")
  }

  fps <- .calc_dets_frame_rate(
    detections,
    frame_col = "Frame",
    timestamp = "Timestamp"
  )

  return(round(fps))

}



#' INTERNAL Check the format of detections dataframe
#'
#' @param detections_df A dataframe of model detections, read from a detections csv file
#'
#' @returns T/F depending on whether the detections are formatted correctly
#'
.check_detections <- function(detections_df) {

  # read column names
  cols <- colnames(detections_df)

  # Minimum required column names
  req.cols <- c("Video",
                "Frame",
                "Timestamp",
                "xc", "yc",
                "xl", "xr",
                "yt", "yb")

  # Check all columns present
  if (!all(req.cols %in% cols)) {
    return(F)
  }

  # Check detections present
  if (nrow(detections_df) == 0) {
    return(F)
  }

  return(T)

}


#' INTERNAL Read a detections csv file in as a dataframe
#'
#' @param detections_path Path to csv of model detections
#'
#' @returns A dataframe of model detections
#'
#' @importFrom data.table fread
.read_detections <- function(detections_path) {

  if (file.exists(detections_path)) {
    d <- data.table::fread(detections_path)

    if (.check_detections(d)) {
      return(d)
    } else {
      stop("Specified detections file does not meet the correct format requirements. Please check the file and try again.")
    }
  } else {
    stop("Specified detections file not found. Please check the file path and try again")
  }

}


#' INTERNAL Calculate median frame rate from frame numbers and timestamps in detection dataframe
#'
#' @param frame Either a numeric vector of frame numbers or a dataframe
#'              containing the frame column.
#' @param timestamp If `frame` is a vector, a numeric vector of timestamps
#'                  in milliseconds. If `frame` is a dataframe, this argument
#'                  should be the name of the timestamp column (string).
#' @param frame_col If `frame` is a dataframe, the name of the frame column (string).
#'
#' @return Median frame rate (frames per second)
#'
#' @examples
#' \dontrun{
#'   df <- data.frame(frame = 1:10, timestamp = seq(0, 900, by = 100))
#'   .calc_dets_frame_rate(df, "frame", "timestamp")
#' }
#'
#'
#' @importFrom stats median

.calc_dets_frame_rate <- function(frame, timestamp = NULL, frame_col = NULL) {
  # Case 1: frame is a dataframe
  if (is.data.frame(frame)) {
    if (is.null(frame_col) || is.null(timestamp)) {
      stop("If 'frame' is a dataframe, provide 'frame_col' and 'timestamp' as column names.")
    }

    frame_vec <- frame[[frame_col]]
    ts_vec <- frame[[timestamp]]
  } else {
    # Case 2: frame and timestamp are vectors
    frame_vec <- frame
    ts_vec <- timestamp
  }

  # Remove any NA rows
  keep <- !(is.na(frame_vec) | is.na(ts_vec))
  frame_vec <- frame_vec[keep]
  ts_vec <- ts_vec[keep]

  # Ensure numeric
  frame_vec <- as.numeric(frame_vec)
  ts_vec <- as.numeric(ts_vec)

  # Order by frame number
  ord <- order(frame_vec)
  frame_vec <- frame_vec[ord]
  ts_vec <- ts_vec[ord]

  # Calculate diffs
  frame_diffs <- diff(frame_vec)
  time_diffs_sec <- diff(ts_vec) / 1000

  # Avoid division by zero
  valid <- time_diffs_sec > 0

  return(median(frame_diffs[valid] / time_diffs_sec[valid]))
}


#' INTERNAL Downsample detections to a target frame rate
#'
#' @param df Dataframe containing detection data
#' @param frame_col Name of frame number column (string)
#' @param dets_fps Current frame rate of detections
#' @param state_fps Desired frame rate
#'
#' @return Downsampled dataframe
.downsample_to_fps <- function(df, frame_col, dets_fps, state_fps) {
  if (state_fps > dets_fps) {
    warning("Desired frame rate is higher than detection frame rate; returning original data.")
    return(df)
  }

  step <- dets_fps / state_fps  # how many original frames to skip
  keep_frames <- round(seq(
    from = min(df[[frame_col]], na.rm = TRUE),
    to   = max(df[[frame_col]], na.rm = TRUE),
    by   = step
  ))

  df[df[[frame_col]] %in% keep_frames, ]
}





