# 32-bit float split thresholds -------------------
#
# Several model packages store split thresholds and feature values as 32-bit
# floats and compare them as floats, while R holds everything as doubles.
# Translating the comparison literally sends any row whose value rounds to the
# threshold down the wrong branch.
#
# The fix is to move the threshold to the midpoint between it and the adjacent
# float, so that a comparison in doubles partitions the values exactly the way
# the model's float comparison does. Which neighbour to use depends on which
# side of the comparison the threshold's own value belongs to:
#
# - `side = "lower"`, for `value < threshold`, as in xgboost. `mtcars$wt` of
#   3.19 is below the reported threshold of 3.19000006 as a double but equal to
#   it as a float, so xgboost sends it right where a naive translation sends it
#   left. Every value that rounds to the threshold must land above the boundary.
# - `side = "upper"`, for `value <= threshold`, as in Cubist. A `disp` of 95.1
#   is above the stored threshold of 95.099998 as a double but equal to it as a
#   float, so Cubist takes the `<=` branch where a naive translation does not.
#   Every value that rounds to the threshold must land below the boundary.

# `writeBin()` writes an integer vector as an integer, which then reads back as
# a float made of those bits, so the coercion has to happen first (#313).
as_f32 <- function(x) {
  x <- as.numeric(x)
  readBin(writeBin(x, raw(), size = 4), "double", size = 4, n = length(x))
}

f32_bits <- function(x) {
  readBin(writeBin(x, raw(), size = 4), "integer", size = 4, n = length(x))
}

f32_from_bits <- function(bits) {
  as_f32(readBin(
    writeBin(bits, raw(), size = 4),
    "double",
    size = 4,
    n = length(bits)
  ))
}

# One representable double away from a finite x, in the direction of `dir`.
# A step of abs(x) * eps can advance by two doubles after rounding and put
# the intervening double on the wrong side of a split.
next_double <- function(x, dir) {
  finite <- is.finite(x)
  out <- x + dir * pmax(abs(x), .Machine$double.xmin) * .Machine$double.eps
  a <- abs(x[finite])
  scale <- 2^pmin(floor(log2(a)), .Machine$double.max.exp - 1)
  # log2 can round up just below an exact power of two.
  scale[scale > a] <- scale[scale > a] / 2
  step <- pmax(
    scale * .Machine$double.eps,
    .Machine$double.xmin * .Machine$double.eps
  )
  # At a normal power of two (above the smallest normal), the spacing is
  # half as large on the side towards zero.
  towards_zero <- sign(x[finite]) != dir & a == scale &
    scale > .Machine$double.xmin
  step[towards_zero] <- step[towards_zero] / 2
  out[finite] <- x[finite] + dir * step
  out
}

f32_split_boundary <- function(x, side = c("lower", "upper")) {
  side <- match.arg(side)

  out <- as.numeric(x)

  # A threshold that is not finite, or that overflows the float range, has no
  # adjacent float to take a midpoint with: incrementing the bit pattern of
  # `Inf` crosses into `NaN`, and a `NaN` boundary makes every comparison
  # `FALSE`, so the model silently mispredicts. Those are left alone (#313).
  keep <- !is.na(out) & is.finite(as_f32(out))
  if (!any(keep)) {
    return(out)
  }

  f32 <- as_f32(out[keep])
  bits <- f32_bits(f32)

  # Floats are stored as sign and magnitude, so stepping away from zero means
  # incrementing the bit pattern and stepping toward zero means decrementing it.
  # `step` is the increment for a positive value; negatives take the opposite.
  step <- if (side == "lower") -1L else 1L
  neighbour <- bits + step
  negative <- f32 < 0
  neighbour[negative] <- bits[negative] - step

  # Zero has no signed neighbour to decrement, so name the adjacent subnormal
  # directly: 0x80000001 below zero, 0x00000001 above it.
  neighbour[f32 == 0] <- if (side == "lower") -2147483647L else 1L

  mid <- (f32_from_bits(neighbour) + f32) / 2

  # The midpoint of two floats is exactly representable as a double, so a value
  # can sit precisely on it, and there the boundary cannot express what the
  # model does: rounding the midpoint to a float is a tie, resolved to whichever
  # of the two neighbours has an even mantissa. When that is the neighbour rather
  # than the threshold, the model reads the midpoint as being on the far side of
  # the split, so the boundary has to move one double past it to agree. About
  # half of all thresholds land this way.
  ties_to_neighbour <- as_f32(mid) != f32
  mid[ties_to_neighbour] <- next_double(
    mid[ties_to_neighbour],
    if (side == "lower") 1 else -1
  )

  out[keep] <- mid
  out
}
