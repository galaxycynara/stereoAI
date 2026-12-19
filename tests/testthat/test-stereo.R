test_that("process_single_photo renders valid anaglyph and stereopair dimensions with mock AI", {
  skip_if_not_installed("reticulate")
  skip_if(!reticulate::py_module_available("PIL") ||
          !reticulate::py_module_available("numpy") ||
          !reticulate::py_module_available("cv2"),
          "Python PIL/numpy/cv2 modules not available")

  tmp_dir <- tempdir()
  in_img  <- file.path(tmp_dir, "synthetic_test.png")
  depth_f <- file.path(tmp_dir, "synthetic_test_depth.png")
  ana_out <- file.path(tmp_dir, "synthetic_anaglyph.png")
  stp_out <- file.path(tmp_dir, "synthetic_stereopair.png")

  arr <- array(runif(100 * 200 * 3), dim = c(100, 200, 3))
  magick::image_write(magick::image_read(arr), in_img)

  np <- reticulate::import("numpy")
  py_mock <- list(
    PIL = reticulate::import("PIL"),
    np = np,
    cv2 = reticulate::import("cv2"),
    estimator = function(pil_img) {
      w_h <- unlist(reticulate::py_to_r(pil_img$size))
      grad <- matrix(seq(0, 1, length.out = w_h[1] * w_h[2]), nrow = w_h[2], ncol = w_h[1])
      list(depth = np$array(grad))
    }
  )

  res_ana <- process_single_photo(
    image_path = in_img,
    output_path = ana_out,
    py = py_mock,
    depth_path = depth_f,
    save_depth = TRUE,
    max_width = 100,
    max_shift_px = 10,
    mode = "anaglyph",
    inpaint = TRUE
  )

  expect_true(file.exists(ana_out))
  expect_true(file.exists(depth_f))
  info_ana <- magick::image_info(res_ana)
  expect_equal(info_ana$width, 100)
  expect_equal(info_ana$height, 50)

  py_no_ai <- py_mock
  py_no_ai$estimator <- NULL

  res_stp <- process_single_photo(
    image_path = in_img,
    output_path = stp_out,
    py = py_no_ai,
    depth_path = depth_f,
    use_cached_depth = TRUE,
    max_width = 100,
    max_shift_px = 10,
    mode = "stereopair",
    inpaint = FALSE
  )

  expect_true(file.exists(stp_out))
  info_stp <- magick::image_info(res_stp)
  expect_equal(info_stp$width, 200)
  expect_equal(info_stp$height, 50)
})

test_that("batch_stereo throws informative error for missing input directory", {
  expect_error(batch_stereo("non_existent_folder_xyz"), "Input directory does not exist")
})


test_that("crosseyed stereopair swaps left and right halves relative to parallel", {
  skip_if_not_installed("reticulate")
  skip_if(!reticulate::py_module_available("PIL") ||
          !reticulate::py_module_available("numpy") ||
          !reticulate::py_module_available("cv2"),
          "Python PIL/numpy/cv2 modules not available")

  tmp_dir <- tempdir()
  in_img  <- file.path(tmp_dir, "layout_test.png")
  par_out <- file.path(tmp_dir, "layout_parallel.png")
  crs_out <- file.path(tmp_dir, "layout_crosseyed.png")

  arr <- array(runif(40 * 80 * 3), dim = c(40, 80, 3))
  magick::image_write(magick::image_read(arr), in_img)

  np <- reticulate::import("numpy")
  py_mock <- list(
    PIL = reticulate::import("PIL"),
    np = np,
    cv2 = reticulate::import("cv2"),
    estimator = function(pil_img) {
      w_h <- unlist(reticulate::py_to_r(pil_img$size))
      grad <- matrix(seq(0, 1, length.out = w_h[1] * w_h[2]), nrow = w_h[2], ncol = w_h[1])
      list(depth = np$array(grad))
    }
  )

  res_par <- process_single_photo(in_img, par_out, py_mock, max_width = 80, max_shift_px = 12, mode = "stereopair", layout = "parallel", inpaint = FALSE)
  res_crs <- process_single_photo(in_img, crs_out, py_mock, max_width = 80, max_shift_px = 12, mode = "stereopair", layout = "crosseyed", inpaint = FALSE)

  par_data <- as.integer(magick::image_data(res_par))
  crs_data <- as.integer(magick::image_data(res_crs))

  # Left half of parallel (1:80) must equal right half of crosseyed (81:160)
  expect_equal(par_data[, 1:80, ], crs_data[, 81:160, ])
  expect_equal(par_data[, 81:160, ], crs_data[, 1:80, ])
})
