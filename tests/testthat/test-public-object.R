context("Public object tests")

test_that("basic usage of get_object for anonymous user", {
    expect_true(is.raw(get_object(object = "README.analysis_history", bucket = "1000genomes", key = "", secret = "", region = "us-east-1")))
})

test_that("object_size handles large objects exceeding 32-bit integer range", {
    local_mocked_bindings(
        s3HTTP = function(...) structure(TRUE, "content-length" = "17350435674"),
        .package = "aws.s3"
    )
    expect_warning(
        sz <- object_size("large-object", bucket = "example-bucket"),
        NA
    )
    expect_equal(sz, 17350435674)
    expect_true(is.numeric(sz))
})

test_that("object_size returns NA_real_ when head_object fails", {
    local_mocked_bindings(
        s3HTTP = function(...) structure(FALSE),
        .package = "aws.s3"
    )
    sz <- object_size("missing-object", bucket = "example-bucket")
    expect_true(is.na(sz))
    expect_identical(sz, NA_real_)
})
