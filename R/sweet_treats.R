#' Create playing card box jacket for *Sweet Treats!*
#'
#' `pcbj_sweet_treats()` creates a playing card box jacket for the game
#' *Sweet Treats!* by Brian Garthwaite.
#' @inheritParams pcbj_english_pattern
#' @return The output file name invisibly.  As a side effect creates a pdf file.
#' @export
pcbj_sweet_treats <- function(
	output = NULL,
	...,
	paper = getOption("papersize", "letter"),
	instructions = FALSE
) {
	check_dots_empty()
	check_sbgjackets_dependencies()
	current_dev <- grDevices::dev.cur()
	on.exit(restore_devices(current_dev), add = TRUE)

	background_col <- "white"
	text_col <- "black"

	url <- "https://boardgamegeek.com/filepage/178351/sweet-treats-cards"
	bm_backs <- cache_url(url, "Sweet_Treats_cards_-_1st_edition.pdf", download = FALSE) |>
		pnpmisc::pdf_render_bm_pixmap(page = 2L, dpi = 300) |>
		pnpmisc::bm_split_layout(layout = "poker_3x3")
	front <- rasterGrob(clean_card_edges(bm_backs[["piece.5"]]), height = unit(3.5, "in"))

	back_notes <- r"(
		# Sweet Treats!

		A children's game of set collection by Brian Garthwaite

		# Contents

		* 36 Treat cards
		* 9 Flavor cards
		* 4 Scoring Aid cards

		# Links

		* <https://boardgamegeek.com/boardgame/275551/sweet-treats>
	)"
	back <- backNotesGrob(back_notes, col = text_col, size = "poker")

	spine <- gList(
		spineTextGrob("Sweet Treats!", col = text_col, size = "poker"),
		# BGG has no weight votes yet so the weight is a guess for a children's set collection game
		spineIconGrob(1:4, 20, 1.0, col = text_col, size = "poker")
	)

	xmp <- xmp(
		creator = "Trevor L. Davis",
		date_created = "2026",
		spdx_id = "CC-BY-NC-4.0",
		title = "Sweet Treats! Playing Card Box Jacket"
	)
	credits <- r"(
		* *Sweet Treats!* by Brian Garthwaite

		  + <https://boardgamegeek.com/filepage/178351/sweet-treats-cards>
		  + Print and Play First Edition
		  + Creative Commons Attribution-NonCommercial 4.0 License
		  + Front cover is a card back with its cut-lines removed
	)"
	inner <- creditsGrob(xmp, credits, icons = TRUE, size = "poker", cex = 0.85)

	pdf_create_poker_jacket(
		output = output,
		front = front,
		back = back,
		spine = spine,
		inner = inner,
		paper = paper,
		bg = background_col
	) |>
		pdf_polish_jacket(xmp = xmp, instructions = instructions)
}

# The cut-lines and crosshairs (and their JPEG halos) lie within `n` pixels of the card edges
# and are darker than the art they were drawn over.
# So in those edge strips replace each pixel with the pixel just inside the strip
# whenever that inner pixel is lighter.
# NB. this also erases any art in the strips that is darker than the pixel just inside
# so it is only suitable for cards whose art stays clear of the edges.
clean_card_edges <- function(bm, n = 9L) {
	m <- as.matrix(grDevices::as.raster(bm))
	nr <- nrow(m)
	nc <- ncol(m)
	left <- seq_len(n)
	right <- nc + 1L - seq_len(n)
	top <- seq_len(n)
	bottom <- nr + 1L - seq_len(n)
	m[, left] <- lighten_strip(m[, left], m[, n + 1L])
	m[, right] <- lighten_strip(m[, right], m[, nc - n])
	m[top, ] <- t(lighten_strip(t(m[top, ]), m[n + 1L, ]))
	m[bottom, ] <- t(lighten_strip(t(m[bottom, ]), m[nr - n, ]))
	grDevices::as.raster(m)
}

lighten_strip <- function(strip, inner) {
	luminance <- \(x) colSums(grDevices::col2rgb(x))
	inner <- rep_len(inner, length(strip))
	i <- which(luminance(inner) > luminance(strip))
	strip[i] <- inner[i]
	strip
}
