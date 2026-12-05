save_3d_sw_test_png = function(code, path) {
  code
  path
}

compare_image = function(path1, path2) {
  reference = png::readPNG(path1)
  rendered = png::readPNG(path2)
  if (identical(reference, rendered)) {
    return(TRUE)
  }

  # The symmetric camera with one sample per pixel can put a center-column
  # ray on a shared face boundary. Either face can supply
  # the debug normal there. Keep exact equality everywhere else.
  if (!identical(dim(reference), c(100L, 100L, 3L)) ||
      !identical(dim(reference), dim(rendered))) {
    return(FALSE)
  }
  changed = which(apply(reference != rendered, c(1L, 2L), any), arr.ind = TRUE)
  if (nrow(changed) > 25L || any(changed[, 2L] != 50L)) {
    return(FALSE)
  }

  # Only accept ties at a sharp boundary visible in both images.
  for (row in changed[, 1L]) {
    rows = seq.int(max(1L, row - 1L), min(100L, row + 1L))
    reference_patch = reference[rows, 49:51, , drop = FALSE]
    rendered_patch = rendered[rows, 49:51, , drop = FALSE]
    contrast = function(channel) {
      return(diff(range(channel)))
    }
    if (max(apply(reference_patch, 3L, contrast)) < 0.2 ||
        max(apply(rendered_patch, 3L, contrast)) < 0.2) {
      return(FALSE)
    }
  }
  return(TRUE)
}

test_that("normal snapshots only allow a small number of center-column edge ties", {
  reference = array(0.2, c(100L, 100L, 3L))
  reference[1:70, 51:100, ] = 0.8
  old = tempfile(fileext = ".png")
  new = tempfile(fileext = ".png")
  on.exit(unlink(c(old, new)), add = TRUE)
  png::writePNG(reference, old)

  rendered = reference
  rendered[30L, 50L, ] = 0.8
  png::writePNG(rendered, new)
  expect_true(compare_image(old, new))

  rendered = reference
  rendered[30L, 51L, ] = 0.2
  png::writePNG(rendered, new)
  expect_false(compare_image(old, new))

  rendered = reference
  rendered[85L, 50L, ] = 0.25
  png::writePNG(rendered, new)
  expect_false(compare_image(old, new))

  rendered = reference
  rendered[1:26, 50L, ] = 0.8
  png::writePNG(rendered, new)
  expect_false(compare_image(old, new))
})

library(rayrender)

run_tests_bevel = function(argument_grid, plot_prefix="", interactive_run=FALSE, seed = 1, ...) {
  stopifnot(inherits(argument_grid,"data.frame"))
  for(i in seq_len(nrow(argument_grid))){
    args = unlist(argument_grid[i,], recursive = FALSE)
    test_filename = sprintf("%s_test%i.png",
                            plot_prefix , i)
    path = tempfile(fileext = ".png")
    skip = FALSE
    args = append(args, ...)
    poly_bevel_mesh = tryCatch({
      do.call("generate_beveled_polygon", args = args)
    }, error = function(e) {
      expect_snapshot_error(do.call("generate_beveled_polygon", args = args))
      skip <<- TRUE
    })
    if(skip) {
      next
    }
    if(interactive_run) {
      set.seed(seed)
      raymesh_model(poly_bevel_mesh, material = diffuse(color="dodgerblue"), override_material = TRUE) |>
        add_object(sphere(y=15,x=10,z=-10,material=light(intensity = 200))) |>
        add_object(sphere(y=-15,x=10,z=-10,material=light(intensity = 200))) |>

        render_scene(lookfrom=c(10,10,0), sample_method = "sobol_blue",fov=50,
                     preview=TRUE, debug_channel="normal",
                     samples=1, width=100,height=100)
    } else {
      set.seed(seed)
      raymesh_model(poly_bevel_mesh, material = diffuse(color="dodgerblue"), override_material = TRUE) |>
        add_object(sphere(y=15,x=10,z=-10,material=light(intensity = 200))) |>
        add_object(sphere(y=-15,x=10,z=-10,material=light(intensity = 200))) |>

        render_scene(lookfrom=c(10,10,0), sample_method = "sobol_blue",fov=50,
                     filename = path, preview=FALSE,debug_channel="normal",
                     samples=1, width=100,height=100)
      expect_snapshot_file(path = path, name = test_filename, compare = compare_image)
    }
  }
}

test_that("Checking generate_beveled_polygon() raw extrusion ", {
  vertices = matrix(c(0,0, 7,0, 7,7, 0,7, 0,0), ncol = 2, byrow = TRUE)-3.5
  # Holes inside the polygon
  hole_1 = matrix(c(1,1, 2,1, 2,2, 1,2, 1,1), ncol = 2, byrow = TRUE)[5:1,]-3.5
  hole_2 = matrix(c(5,5, 6,5, 6,6, 5,6, 5,5), ncol = 2, byrow = TRUE)[5:1,]-3.5
  skeleton = skeletonize(vertices, holes = list(hole_1,hole_2))
  set.seed(1)

  generate_polygon_args = expand.grid(bevel_offsets = list(c(0.25,0.5,1,1.5,2)),
                              bevel_heights = list(c(0.25,0.25,0.5,0.5,0.75)*2),
                              raw_offsets = list(TRUE),
                              raw_heights = list(TRUE),
                              base = list(FALSE, TRUE),
                              set_max_height = list(TRUE, FALSE),
                              sides = list(TRUE, FALSE),
                              max_height = list(3),
                              double_sided = list(TRUE, FALSE),
                              base_height = list(NA, -1.5,-0.5,0.5),
                              vertical_offset = list(NA,-0.5,0.5))

  run_tests_bevel(generate_polygon_args, plot_prefix = "bevel_raw", interactive_run = FALSE,
                  seed = 1,
                  list(skeleton = skeleton))
})


