#' Install Python Dependencies for stereoAI
#' @param env_name Virtual environment name.
#' @param force Recreate environment if it exists.
#' @export
install_stereo_ai <- function(env_name = "r-stereo-ai", force = FALSE) {
  if (!reticulate::virtualenv_exists(env_name) || isTRUE(force)) {
    reticulate::virtualenv_create(env_name, force = force)
  }
  reticulate::py_install(
    packages = c("torch", "torchvision", "transformers", "pillow", "numpy", "opencv-python"),
    envname = env_name
  )
  invisible(TRUE)
}

#' Initialize the stereoAI Python Engine
#' @param env_name Virtual environment name.
#' @param device Computation device: "cpu", "cuda", or "mps".
#' @param load_ai Load Depth Anything V2 model into memory.
#' @export
init_stereo_engine <- function(env_name = "r-stereo-ai", device = "cpu", load_ai = TRUE) {
  reticulate::use_virtualenv(env_name, required = TRUE)
  py_pkgs <- list(
    PIL = reticulate::import("PIL"),
    np = reticulate::import("numpy"),
    cv2 = reticulate::import("cv2"),
    estimator = NULL
  )
  if (isTRUE(load_ai)) {
    transformers <- reticulate::import("transformers")
    message("Loading Depth Anything V2 model...")
    py_pkgs$estimator <- transformers$pipeline(
      task = "depth-estimation",
      model = "depth-anything/Depth-Anything-V2-Small-hf",
      device = device
    )
  }
  return(py_pkgs)
}

save_depth_sidecar <- function(depth_norm, depth_path, py) {

  # python needs this to recognize "~" paths
  if (!is.null(depth_path)) {
    depth_path <- path.expand(depth_path)
  }

  depth_16 <- round(depth_norm * 65535)
  depth_uint16 <- py$np$array(depth_16, dtype = "uint16")
  py$cv2$imwrite(depth_path, depth_uint16)
}

load_depth_sidecar <- function(depth_path, target_w, target_h, py) {

  # python needs this to recognize "~" paths
  if (!is.null(depth_path)) {
    depth_path <- path.expand(depth_path)
  }

  raw_depth <- py$cv2$imread(depth_path, py$cv2$IMREAD_UNCHANGED)
  if (is.null(raw_depth)) stop("Could not read sidecar depth file: ", depth_path)

  depth_mat <- if (inherits(raw_depth, "python.builtin.object")) reticulate::py_to_r(raw_depth) else raw_depth
  dims <- dim(depth_mat) # c(height, width)

  if (dims[2] != target_w || dims[1] != target_h) {
    resized_py <- py$cv2$resize(
      py$np$array(depth_mat, dtype = "uint16"),
      reticulate::tuple(as.integer(target_w), as.integer(target_h)),
      interpolation = py$cv2$INTER_CUBIC
    )
    depth_mat <- if (inherits(resized_py, "python.builtin.object")) reticulate::py_to_r(resized_py) else resized_py
  }

  max_val <- if (max(depth_mat) > 255) 65535 else 255
  return(depth_mat / max_val)
}
