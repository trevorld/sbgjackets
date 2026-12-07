test_that("`pcbj_sweet_treats()`", {
	skip_if_not(has_runtime_dependencies())
	skip_if_not(cache_has("Sweet_Treats_cards_-_1st_edition.pdf"))
	f <- pcbj_sweet_treats()
	expect_true(file.exists(f))
	unlink(f)
})

test_that("`clean_card_edges()`", {
	m <- matrix("white", nrow = 6L, ncol = 6L)
	m[c(1L, 6L), ] <- "black"
	m[, c(1L, 6L)] <- "black"
	m[4L, 4L] <- "red"
	r <- as.matrix(clean_card_edges(grDevices::as.raster(m), n = 1L))
	expect_equal(sum(r == "black"), 0L)
	expect_equal(r[4L, 4L], "red")

	m <- matrix("black", nrow = 6L, ncol = 6L)
	m[c(1L, 6L), ] <- "white"
	m[, c(1L, 6L)] <- "white"
	r <- as.matrix(clean_card_edges(grDevices::as.raster(m), n = 1L))
	expect_equal(sum(r == "white"), 20L)
})
