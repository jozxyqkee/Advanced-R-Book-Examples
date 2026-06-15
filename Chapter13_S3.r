# Section 13: S3

# An S3 object is a base type with at least a class attribute (other attributes may be used to store other data).
# An S3 object behaves differently from its underlying base type whenever it’s passed to a generic (short for generic function).
# A generic function defines an interface, which uses a different implementation depending on the class of an argument (almost always the first argument). Many base R functions are generic, including the important `print()`.

### 13.1.1
library(sloop)

### 13.2.1
f <- factor(c("a", "b", "c"))

typeof(f)
#> [1] "integer"
attributes(f)
#> $levels
#> [1] "a" "b" "c"
#> 
#> $class
#> [1] "factor"

### 13.2.2
unclass(f)
#> [1] 1 2 3
#> attr(,"levels")
#> [1] "a" "b" "c"

### 13.2.3
ftype(print)
#> [1] "S3"      "generic"
ftype(str)
#> [1] "S3"      "generic"
ftype(unclass)
#> [1] "primitive"

### 13.2.4
print(f)
#> [1] a b c
#> Levels: a b c

# stripping class reverts to integer behaviour
print(unclass(f))
#> [1] 1 2 3
#> attr(,"levels")
#> [1] "a" "b" "c"

### 13.2.5
time <- strptime(c("2017-01-01", "2020-05-04 03:21"), "%Y-%m-%d")
str(time)
#>  POSIXlt[1:2], format: "2017-01-01" "2020-05-04"

str(unclass(time))
#> List of 11
#>  $ sec   : num [1:2] 0 0
#>  $ min   : int [1:2] 0 0
#>  $ hour  : int [1:2] 0 0
#>  $ mday  : int [1:2] 1 4
#>  $ mon   : int [1:2] 0 4
#>  $ year  : int [1:2] 117 120
#>  $ wday  : int [1:2] 0 1
#>  $ yday  : int [1:2] 0 124
#>  $ isdst : int [1:2] 0 0
#>  $ zone  : chr [1:2] "UTC" "UTC"
#>  $ gmtoff: int [1:2] 0 0
#>  - attr(*, "tzone")= chr "UTC"
#>  - attr(*, "balanced")= logi TRUE

### 13.2.6
s3_dispatch(print(f))
#> => print.factor
#>  * print.default

### 13.2.7
ftype(t.test)
#> [1] "S3"      "generic"
ftype(t.data.frame)
#> [1] "S3"     "method"

### 13.2.8
weighted.mean.Date
#> Error: object 'weighted.mean.Date' not found

s3_get_method(weighted.mean.Date)
#> function (x, w, ...) 
#> .Date(weighted.mean(unclass(x), w, ...))
#> <bytecode: 0x556c24d30ab8>
#> <environment: namespace:stats>

### 13.3.1
# Create and assign class in one step
x <- structure(list(), class = "my_class")

# Create, then set class
x <- list()
class(x) <- "my_class"

### 13.3.2
class(x)
#> [1] "my_class"
inherits(x, "my_class")
#> [1] TRUE
inherits(x, "your_class")
#> [1] FALSE

# 13.3.3
# Create a linear model
mod <- lm(log(mpg) ~ log(disp), data = mtcars)
class(mod)
#> [1] "lm"
print(mod)
#> 
#> Call:
#> lm(formula = log(mpg) ~ log(disp), data = mtcars)
#> 
#> Coefficients:
#> (Intercept)    log(disp)  
#>       5.381       -0.459

# Turn it into a date (?!)
class(mod) <- "Date"

# Unsurprisingly this doesn't work very well
print(mod)
#> Error in as.POSIXlt(.Internal(Date2POSIXlt(x, tz)), tz = tz): 'list' object
#> cannot be coerced to type 'double'

### 13.3.4
new_Date <- function(x = double()) {
    stopifnot(is.double(x))
    structure(x, class = "Date")
}

new_Date(c(-1, 0, 1))
#> [1] "1969-12-31" "1970-01-01" "1970-01-02"

### 13.3.5
new_difftime <- function(x = double(), units = "secs") {
    stopifnot(is.double(x))
    units <- match.arg(units, c("secs", "mins", "hours", "days", "weeks"))
    
    structure(x,
              class = "difftime",
              units = units
    )
}

new_difftime(c(1, 10, 3600), "secs")
#> Time differences in secs
#> [1]    1   10 3600
new_difftime(52, "weeks")
#> Time difference of 52 weeks

# 13.3.6
new_factor <- function(x = integer(), levels = character()) {
    stopifnot(is.integer(x))
    stopifnot(is.character(levels))
    
    structure(
        x,
        levels = levels,
        class = "factor"
    )
}

new_factor(1:5, "a")
#> Error in as.character.factor(x): malformed factor
new_factor(0:1, "a")
#> Error in as.character.factor(x): malformed factor

### 13.3.7
validate_factor <- function(x) {
    values <- unclass(x)
    levels <- attr(x, "levels")
    
    if (!all(!is.na(values) & values > 0)) {
        stop(
            "All `x` values must be non-missing and greater than zero",
            call. = FALSE
        )
    }
    
    if (length(levels) < max(values)) {
        stop(
            "There must be at least as many `levels` as possible values in `x`",
            call. = FALSE
        )
    }
    
    x
}

validate_factor(new_factor(1:5, "a"))
#> Error: There must be at least as many `levels` as possible values in `x`
validate_factor(new_factor(0:1, "a"))
#> Error: All `x` values must be non-missing and greater than zero

### 13.3.8
new_difftime(1:10)
#> Error in new_difftime(1:10): is.double(x) is not TRUE

### 13.3.9
difftime <- function(x = double(), units = "secs") {
    x <- as.double(x)
    new_difftime(x, units = units)
}

difftime(1:10)
#> Time differences in secs
#>  [1]  1  2  3  4  5  6  7  8  9 10

### 13.3.10
factor <- function(x = character(), levels = unique(x)) {
    ind <- match(x, levels)
    validate_factor(new_factor(ind, levels))
}

factor(c("a", "a", "b"))
#> [1] a a b
#> Levels: a b

# 13.3.11
POSIXct <- function(year = integer(), 
                    month = integer(), 
                    day = integer(), 
                    hour = 0L, 
                    minute = 0L, 
                    sec = 0, 
                    tzone = "") {
    ISOdatetime(year, month, day, hour, minute, sec, tz = tzone)
}

POSIXct(2020, 1, 1, tzone = "America/New_York")
#> [1] "2020-01-01 EST"

### 13.4.1
mean
#> function (x, ...) 
#> UseMethod("mean")
#> <bytecode: 0x556c203db170>
#> <environment: namespace:base>

### 13.4.2
my_new_generic <- function(x) {
    UseMethod("my_new_generic")
}

### 13.4.3
x <- Sys.Date()
s3_dispatch(print(x))
#> => print.Date
#>  * print.default

### 13.4.4
x <- matrix(1:10, nrow = 2)
s3_dispatch(mean(x))
#>    mean.matrix
#>    mean.integer
#>    mean.numeric
#> => mean.default

s3_dispatch(sum(Sys.time()))
#>    sum.POSIXct
#>    sum.POSIXt
#>    sum.default
#> => Summary.POSIXct
#>    Summary.POSIXt
#>    Summary.default
#> -> sum (internal)

### 13.4.5
s3_methods_generic("mean")
#> # A tibble: 7 × 4
#>   generic class      visible source             
#>   <chr>   <chr>      <lgl>   <chr>              
#> 1 mean    Date       TRUE    base               
#> 2 mean    default    TRUE    base               
#> 3 mean    difftime   TRUE    base               
#> 4 mean    POSIXct    TRUE    base               
#> 5 mean    POSIXlt    TRUE    base               
#> 6 mean    quosure    FALSE   registered S3method
#> 7 mean    vctrs_vctr FALSE   registered S3method

s3_methods_class("ordered")
#> # A tibble: 4 × 4
#>   generic       class   visible source             
#>   <chr>         <chr>   <lgl>   <chr>              
#> 1 as.data.frame ordered TRUE    base               
#> 2 Ops           ordered TRUE    base               
#> 3 relevel       ordered FALSE   registered S3method
#> 4 Summary       ordered TRUE    base

### 13.5.1
x <- as.POSIXlt(ISOdatetime(2020, 1, 1, 0, 0, 1:3))
x
#> [1] "2020-01-01 00:00:01 UTC" "2020-01-01 00:00:02 UTC"
#> [3] "2020-01-01 00:00:03 UTC"

length(x)
#> [1] 3
length(unclass(x))
#> [1] 11

x[[1]] # the first date time
#> [1] "2020-01-01 00:00:01 UTC"
unclass(x)[[1]] # the first component, the number of seconds
#> [1] 1 2 3

### 13.5.2
x <- data.frame(x = 1:100, y = 1:100)
length(x)
#> [1] 2
nrow(x)
#> [1] 100

### 13.5.3
mod <- lm(mpg ~ wt, data = mtcars)
length(mod)
#> [1] 12

### 13.6.1
class(ordered("x"))
#> [1] "ordered" "factor"
class(Sys.time())
#> [1] "POSIXct" "POSIXt"

### 13.6.2
s3_dispatch(print(ordered("x")))
#>    print.ordered
#> => print.factor
#>  * print.default
s3_dispatch(print(Sys.time()))
#> => print.POSIXct
#>    print.POSIXt
#>  * print.default

### 13.6.3
s3_dispatch(ordered("x")[1])
#>    [.ordered
#> => [.factor
#>    [.default
#> -> [ (internal)
s3_dispatch(Sys.time()[1])
#> => [.POSIXct
#>    [.POSIXt
#>    [.default
#> -> [ (internal)

### 13.6.4
new_secret <- function(x = double()) {
    stopifnot(is.double(x))
    structure(x, class = "secret")
}

print.secret <- function(x, ...) {
    print(strrep("x", nchar(x)))
    invisible(x)
}

x <- new_secret(c(15, 1, 456))
x
#> [1] "xx"  "x"   "xxx"

### 13.6.5
s3_dispatch(x[1])
#>    [.secret
#>    [.default
#> => [ (internal)
x[1]
#> [1] 15

### 13.6.6
`[.secret` <- function(x, i) {
    new_secret(x[i])
}

### 13.6.7
`[.secret` <- function(x, i) {
    x <- unclass(x)
    new_secret(x[i])
}
x[1]
#> [1] "xx"

### 13.6.8
`[.secret` <- function(x, i) {
    new_secret(NextMethod())
}
x[1]
#> [1] "xx"

### 13.6.9
s3_dispatch(x[1])
#> => [.secret
#>    [.default
#> -> [ (internal)

### 13.6.10
new_secret <- function(x, ..., class = character()) {
    stopifnot(is.double(x))
    
    structure(
        x,
        ...,
        class = c(class, "secret")
    )
}

### 13.6.11
new_supersecret <- function(x) {
    new_secret(x, class = "supersecret")
}

print.supersecret <- function(x, ...) {
    print(rep("xxxxx", length(x)))
    invisible(x)
}

x2 <- new_supersecret(c(15, 1, 456))
x2
#> [1] "xxxxx" "xxxxx" "xxxxx"

### 13.6.12
`[.secret` <- function(x, ...) {
    new_secret(NextMethod())
}

x2[1:3]
#> [1] "xx"  "x"   "xxx"

### 13.6.13
vec_restore.secret <- function(x, to, ...) new_secret(x)
vec_restore.supersecret <- function(x, to, ...) new_supersecret(x)

### 13.6.14
`[.secret` <- function(x, ...) {
    vctrs::vec_restore(NextMethod(), x)
}
x2[1:3]
#> [1] "xxxxx" "xxxxx" "xxxxx"

### 13.7.1
class(matrix(1:5))
#> [1] "matrix" "array"

### 13.7.2
s3_class(matrix(1:5))
#> [1] "matrix"  "integer" "numeric"

### 13.7.3
s3_dispatch(print(matrix(1:5)))
#>    print.matrix
#>    print.integer
#>    print.numeric
#> => print.default

### 13.7.4
x1 <- 1:5
class(x1)
#> [1] "integer"
s3_dispatch(mean(x1))
#>    mean.integer
#>    mean.numeric
#> => mean.default

x2 <- structure(x1, class = "integer")
class(x2)
#> [1] "integer"
s3_dispatch(mean(x2))
#>    mean.integer
#> => mean.default

### 13.7.5
s3_dispatch(Sys.time()[1])
#> => [.POSIXct
#>    [.POSIXt
#>    [.default
#> -> [ (internal)

### 13.7.6
s3_dispatch(sum(Sys.time()))
#>    sum.POSIXct
#>    sum.POSIXt
#>    sum.default
#> => Summary.POSIXct
#>    Summary.POSIXt
#>    Summary.default
#> -> sum (internal)

### 13.7.7
y <- as.difftime(10, units = "mins")
s3_dispatch(abs(y))
#>    abs.difftime
#>    abs.default
#> => Math.difftime
#>    Math.default
#> -> abs (internal)

### 13.7.8
Math.difftime <- function(x, ...) {
    new_difftime(NextMethod(), units = attr(x, "units"))
}

### 13.7.9
date <- as.Date("2017-01-01")
integer <- 1L

date + integer
#> [1] "2017-01-02"
integer + date
#> [1] "2017-01-02"


