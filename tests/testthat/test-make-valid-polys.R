test_that("valid polygon and multipolygon inputs retain their geometry type", {
  polygon <- "POLYGON ((0 0, 0 2, 2 2, 2 0, 0 0))"
  multi <- "MULTIPOLYGON (((3 0, 3 2, 5 2, 5 0, 3 0)))"
  x <- sf::st_sf(id = 1:2, geometry = sf::st_as_sfc(c(polygon, multi), crs = 3005))

  single <- MAKE_VALID_POLYS(x[1, ], 1000)
  expect_equal(as.character(sf::st_geometry_type(single)), "POLYGON")
  expect_equal(single$id, 1)

  mixed <- MAKE_VALID_POLYS(x, 1000)
  expect_equal(as.character(sf::st_geometry_type(mixed)), rep("MULTIPOLYGON", 2))
  expect_equal(mixed$id, 1:2)
  expect_true(all(sf::st_is_valid(mixed)))
})

test_that("collections retain polygons and drop collapsed and empty results", {
  x <- sf::st_sf(
    id = 1:4,
    geometry = sf::st_as_sfc(c(
      "GEOMETRYCOLLECTION (POLYGON ((0 0, 0 2, 2 2, 2 0, 0 0)), LINESTRING (0 0, -1 0))",
      "POLYGON ((3 0, 3 2, 5 2, 5 0, 3 0))",
      "POLYGON ((6 0, 7 0, 8 0, 6 0))",
      "POLYGON EMPTY"
    ), crs = 3005)
  )

  repaired <- MAKE_VALID_POLYS(x, 1000)
  expect_equal(repaired$id, c(2L, 1L))
  expect_equal(as.character(sf::st_geometry_type(repaired)), c("POLYGON", "POLYGON"))
  expect_true(all(sf::st_is_valid(repaired)))
  expect_false(any(sf::st_is_empty(repaired)))
  expect_equal(sf::st_crs(repaired), sf::st_crs(x))
})

test_that("multipart repairs of polygon inputs are split into polygons", {
  x <- sf::st_sf(
    id = 1L,
    geometry = sf::st_as_sfc(
      "POLYGON ((0 0, 2 2, 0 2, 2 0, 0 0))", crs = 3005
    )
  )

  repaired <- MAKE_VALID_POLYS(x, 1000)
  expect_equal(repaired$id, c(1L, 1L))
  expect_equal(as.character(sf::st_geometry_type(repaired)), c("POLYGON", "POLYGON"))
  expect_true(all(sf::st_is_valid(repaired)))
})

test_that("empty results keep their schema and CRS", {
  x <- sf::st_sf(
    id = 1L,
    geometry = sf::st_as_sfc("MULTIPOLYGON EMPTY", crs = 3005)
  )
  result <- MAKE_VALID_POLYS(x, 1000)
  expect_equal(nrow(result), 0L)
  expect_equal(names(result), names(x))
  expect_equal(sf::st_crs(result), sf::st_crs(x))
  expect_s3_class(sf::st_geometry(result), "sfc_MULTIPOLYGON")

  collection <- sf::st_sf(
    id = 1L,
    geometry = sf::st_as_sfc("GEOMETRYCOLLECTION (LINESTRING (0 0, 1 1))", crs = 3005)
  )
  expect_warning(result <- MAKE_VALID_POLYS(collection, 1000), "no geometries")
  expect_equal(nrow(result), 0L)
  expect_s3_class(sf::st_geometry(result), "sfc_POLYGON")
  expect_equal(sf::st_crs(result), sf::st_crs(collection))
})
