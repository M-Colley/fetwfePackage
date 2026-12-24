coefs <- genCoefs(
	G = 3,
	T = 5,
	d = 1,
	density = 0.5,
	eff_size = 1,
	seed = 600
)
pd <- simulateData(
	coefs,
	N = 90,
	sig_eps_sq = 0.5,
	sig_eps_c_sq = 0.5,
	seed = 600
)$pdata

fit <- function(f, data = pd, covs = "cov1", ...) {
	f(
		pdata = data,
		time_var = "time",
		unit_var = "unit",
		treatment = "treatment",
		response = "y",
		covs = covs,
		sig_eps_sq = 0.5,
		sig_eps_c_sq = 0.5,
		...
	)
}
first <- pd$unit == unique(pd$unit)[2] & pd$time == min(pd$time)

test_that("an infinite response is rejected by name (#602)", {
	bad <- pd
	for (value in c(Inf, -Inf)) {
		bad$y[first] <- value
		for (f in list(fetwfe, etwfe, betwfe, twfeCovs)) {
			expect_error(
				fit(f, bad),
				"response column 'y' must not contain infinite values"
			)
		}
	}
})

test_that("a covariate with an infinite first-period value is dropped (#602)", {
	bad <- pd
	for (value in c(Inf, -Inf)) {
		bad$cov1[first] <- value
		for (f in list(fetwfe, etwfe, betwfe, twfeCovs)) {
			expect_warning(
				res <- fit(f, bad),
				"All covariates were removed due to missing values"
			)
			expect_identical(res$d, 0L)
		}
	}
	expect_message(
		suppressWarnings(fit(fetwfe, bad, verbose = TRUE)),
		paste0("missing first period value for unit '", pd$unit[first], "'")
	)
})
