#' Batch Convert a Folder of Photos into Stereo 3D
#' @param input_dir Path to folder containing source images.
#' @param output_dir Path to output directory.
#' @inheritParams process_single_photo
#' @inheritParams init_stereo_engine
#' @export
batch_stereo <- function(input_dir,
                         output_dir = file.path(input_dir, "stereo_out"),
                         max_width = 2000,
                         max_shift_px = 25,
                         mode = c("anaglyph", "stereopair"),
                         layout = c("parallel", "crosseyed"),
                         inpaint = TRUE,
                         desaturate = FALSE,
                         save_depth = TRUE,
                         use_cached_depth = TRUE,
                         device = "cpu",
                         env_name = "r-stereo-ai") {

  # python needs this to recognize "~" paths
  input_dir  <- path.expand(input_dir)
  output_dir <- path.expand(output_dir)


  mode <- match.arg(mode)
  layout <- match.arg(layout)
  if (!dir.exists(input_dir)) stop("Input directory does not exist: ", input_dir)
  if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

  files <- list.files(input_dir, pattern = "\\.(jpg|jpeg|png|webp)$",
                      ignore.case = TRUE, full.names = TRUE)
  files <- files[!grepl("_depth\\.png$", files, ignore.case = TRUE)]

  if (length(files) == 0) {
    message("No supported image files found in ", input_dir)
    return(invisible(character(0)))
  }

  base_names  <- tools::file_path_sans_ext(basename(files))
  depth_paths <- file.path(output_dir, paste0(base_names, "_depth.png"))
  needs_ai    <- !isTRUE(use_cached_depth) || any(!file.exists(depth_paths))

  py <- init_stereo_engine(env_name = env_name, device = device, load_ai = needs_ai)

  out_files <- character(length(files))
  for (i in seq_along(files)) {
    suffix <- if (mode == "stereopair") paste0("stereopair_", layout) else mode
    out_file <- file.path(output_dir, paste0(base_names[i], "_", suffix, ".png"))
    message(sprintf("[%d/%d] Processing %s", i, length(files), basename(files[i])))
    tryCatch({
      process_single_photo(
        image_path = files[i],
        output_path = out_file,
        py = py,
        depth_path = depth_paths[i],
        save_depth = save_depth,
        use_cached_depth = use_cached_depth,
        max_width = max_width,
        max_shift_px = max_shift_px,
        mode = mode,
        layout = layout,
        inpaint = inpaint,
        desaturate = desaturate
      )
      out_files[i] <- out_file
    }, error = function(e) {
      warning("Failed on ", basename(files[i]), ": ", e$message)
    })
  }

  invisible(out_files[nzchar(out_files)])
}

