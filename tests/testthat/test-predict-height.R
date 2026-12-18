test_that("eq_hd_vazquez_veloso_2025 adjusts the slope coefficient correctly", {
  generic_row <- silviculture:::h_d_aitor_tbl[
    silviculture:::h_d_aitor_tbl$species_name == "All the species",
    ]

  skip_if(nrow(generic_row) == 0, "Generic row not available in h_d_aitor_tbl")

  model <- eq_hd_vazquez_veloso_2025(
    "All the species",
    bioregion = "atlantic",
    origin = "plantation",
    mixture = "mix"
  )

  expected_b <- generic_row$b + (-0.0691 + 0.0382 - 0.0390)

  expect_equal(model@params$species_params$b, expected_b)
  expect_equal(model@equation, "vazquez_veloso_2025")
  expect_equal(model@species, "All the species")
})

test_that("eq_hd_vazquez_veloso_2025 matches species case-insensitively and deduplicates generic fallback", {
  mod_canonical <- eq_hd_vazquez_veloso_2025("Pinus pinaster")
  expect_no_warning(mod_lower <- eq_hd_vazquez_veloso_2025("pinus pinaster"))
  expect_equal(mod_lower@species, "Pinus pinaster")
  expect_equal(
    silv_predict_height(25, mod_lower, quiet = TRUE),
    silv_predict_height(25, mod_canonical, quiet = TRUE)
  )

  expect_warning(
    mod_mixed <- eq_hd_vazquez_veloso_2025(c("pinus pinaster", "All the species", "Unknown sp")),
    regexp = "not available"
  )
  expect_equal(mod_mixed@species, c("Pinus pinaster", "All the species", "All the species"))
  expect_equal(nrow(mod_mixed@params$species_params), 2L)

  heights <- silv_predict_height(c(20, 22, 25), mod_mixed, quiet = TRUE)
  expect_length(heights, 3L)
  expect_true(all(is.finite(heights) & heights > 1.3))
})
