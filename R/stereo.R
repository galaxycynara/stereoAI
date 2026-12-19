inpaint_disocclusions <- function(cimg_view, depth_w_h, max_shift_px, py) {
  w <- dim(depth_w_h)[1]
  h <- dim(depth_w_h)[2]
  grad_x <- abs(imager::imgradient(imager::as.cimg(depth_w_h), "x"))
  mask <- grad_x > stats::quantile(grad_x, 0.95)

  k_size <- max(3, round(max_shift_px * 0.6))
  if (k_size %% 2 == 0) k_size <- k_size + 1
  mask_dilated <- imager::dilate_rect(mask, sx = k_size, sy = 3)

  img_arr <- aperm(as.array(cimg_view)[, , 1, , drop = FALSE], c(2, 1, 4, 3)) * 255
  img_int <- array(as.integer(round(pmin(pmax(img_arr, 0), 255))), dim = c(h, w, 3))
  img_uint8 <- reticulate::np_array(img_int, dtype = "uint8", order = "C")

  mask_arr <- t(matrix(as.numeric(mask_dilated), nrow = w, ncol = h)) * 255
  mask_int <- array(as.integer(round(pmin(pmax(mask_arr, 0), 255))), dim = c(h, w))
  mask_uint8 <- reticulate::np_array(mask_int, dtype = "uint8", order = "C")

  inpainted_np <- py$cv2$inpaint(img_uint8, mask_uint8, inpaintRadius = 5, flags = py$cv2$INPAINT_TELEA)
  inpainted_r <- reticulate::py_to_r(inpainted_np) / 255
  dim(inpainted_r) <- c(h, w, 3)

  imager::as.cimg(array(aperm(inpainted_r, c(2, 1, 3)), dim = c(w, h, 1, 3)))
}

#' Generate a Stereo 3D Image from a Single 2D Photograph
#' @param image_path Path to the input image.
#' @param output_path Destination path for the rendered 3D PNG.
#' @param py Engine object returned by init_stereo_engine().
#' @param depth_path Optional path to save or load the 16-bit depth sidecar.
#' @param save_depth Save inferred depth map to depth_path.
#' @param use_cached_depth Reuse depth_path if it already exists.
#' @param max_width Numeric or NULL. Caps image width in pixels.
#' @param max_shift_px Total horizontal pixel disparity range.
#' @param mode Output format: "anaglyph" or "stereopair".
#' @param layout Stereopair arrangement: "parallel" (Left | Right) or "crosseyed" (Right | Left). Ignored in anaglyph mode.
#' @param inpaint Apply OpenCV Telea inpainting along depth cliffs.
#' @param desaturate Reduce saturation by 50% in anaglyph mode.
#' @export
process_single_photo <- function(image_path,
                                 output_path,
                                 py,
                                 depth_path = NULL,
                                 save_depth = TRUE,
                                 use_cached_depth = TRUE,
                                 max_width = 2000,
                                 max_shift_px = 25,
                                 mode = c("anaglyph", "stereopair"),
                                 layout = c("parallel", "crosseyed"),
                                 inpaint = TRUE,
                                 desaturate = FALSE) {

  # python needs this to recognize "~" paths
  image_path  <- path.expand(image_path)
  output_path <- path.expand(output_path)
  if (!is.null(depth_path)) {
    depth_path <- path.expand(depth_path)
  }

  mode <- match.arg(mode)
  layout <- match.arg(layout)

  pil_img <- py$PIL$Image$open(image_path)$convert("RGB")
  orig_size <- unlist(reticulate::py_to_r(pil_img$size))
  w <- orig_size[1]
  h <- orig_size[2]

  if (!is.null(max_width) && !is.na(max_width) && max_width > 0 && w > max_width) {
    scale_factor <- max_width / w
    w <- as.integer(round(w * scale_factor))
    h <- as.integer(round(h * scale_factor))
    pil_img <- pil_img$resize(reticulate::tuple(w, h), py$PIL$Image$Resampling$LANCZOS)
  }

  if (!is.null(depth_path) && isTRUE(use_cached_depth) && file.exists(depth_path)) {
    depth_norm <- load_depth_sidecar(depth_path, target_w = w, target_h = h, py = py)
  } else {
    if (is.null(py$estimator)) {
      stop("AI estimator was not loaded, and no cached depth map was found.")
    }
    result <- py$estimator(pil_img)
    depth_mat <- reticulate::py_to_r(py$np$array(result$depth))
    depth_norm <- (depth_mat - min(depth_mat)) / (max(depth_mat) - min(depth_mat))

    if (isTRUE(save_depth) && !is.null(depth_path)) {
      save_depth_sidecar(depth_norm, depth_path, py)
    }
  }

  img_arr <- reticulate::py_to_r(py$np$array(pil_img)) / 255
  img <- imager::as.cimg(array(aperm(img_arr, c(2, 1, 3)), dim = c(w, h, 1, 3)))
  depth_w_h <- t(depth_norm)

  disparity <- (depth_w_h - 0.5) * max_shift_px
  grid_x <- slice.index(disparity, 1)
  grid_y <- slice.index(disparity, 2)

  map_left_x  <- pmin(pmax(grid_x + disparity / 2, 1), w)
  map_right_x <- pmin(pmax(grid_x - disparity / 2, 1), w)

  left_view  <- imager::imwarp(img, map = function(x, y) list(x = map_left_x, y = grid_y), direction = "backward")
  right_view <- imager::imwarp(img, map = function(x, y) list(x = map_right_x, y = grid_y), direction = "backward")

  if (isTRUE(inpaint)) {
    left_view  <- inpaint_disocclusions(left_view, depth_w_h, max_shift_px, py)
    right_view <- inpaint_disocclusions(right_view, depth_w_h, max_shift_px, py)
  }

  left_magick  <- imager::cimg2magick(left_view)
  right_magick <- imager::cimg2magick(right_view)

  if (isTRUE(desaturate) && mode == "anaglyph") {
    left_magick  <- magick::image_modulate(left_magick, saturation = 50)
    right_magick <- magick::image_modulate(right_magick, saturation = 50)
  }

  if (mode == "anaglyph") {
    r_chan <- magick::image_channel(left_magick, "red")
    g_chan <- magick::image_channel(right_magick, "green")
    b_chan <- magick::image_channel(right_magick, "blue")
    out_img <- magick::image_combine(c(r_chan, g_chan, b_chan), colorspace = "sRGB")
  } else {
    if (layout == "parallel") {
      out_img <- magick::image_append(c(left_magick, right_magick), stack = FALSE)
    } else {
      out_img <- magick::image_append(c(right_magick, left_magick), stack = FALSE)
    }
  }

  magick::image_write(out_img, path = output_path)
  invisible(out_img)
}

