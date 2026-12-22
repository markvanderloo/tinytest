
expect_error(tinytest:::stopf("foo %s","bar"),"foo bar")

expect_equal(tinytest:::humanize(0.3,color=FALSE),"0.3s")
expect_equal(tinytest:::humanize(61,color=FALSE),"1m 1.0s")
expect_equal(tinytest:::humanize(3601,color=FALSE),"1h 0m 1.0s")

t1 <- as.POSIXct("2026-01-01 00:00:00", tz="UTC")
t2 <- as.POSIXct("2026-01-01 00:04:06", tz="UTC")
expect_equal(tinytest:::humanize(difftime(t2, t1, units="secs"), color=FALSE), "4m 6.0s")
expect_equal(tinytest:::humanize(t2 - t1, color=FALSE), "4m 6.0s")
expect_equal(tinytest:::humanize(difftime(t1 + 7200, t1, units="hours"), color=FALSE), "2h 0m 0.0s")



