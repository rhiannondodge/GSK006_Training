if(debug_print) print(glue::glue("Enter: /R/80_helper_functions/custom_statistics.R"))

ll <- function(x) {
  if (all(is.na(x))) {
    return(NA)
  } else {
    ci <- t.test(x, na.action = na.omit)$conf.int
    return(ci[1])
  }
}

ul <- function(x) {
  if (all(is.na(x))) {
    return(NA)
  } else {
    ci <- t.test(x, na.action = na.omit)$conf.int
    return(ci[2])
  }
}

mean2 <- function(x) {
  if (all(is.na(x))) {
    return(NA)
  } else {
    return(meanse(x, na.rm=TRUE)[1])
  }
}

sd2 <- function(x) {
  if (all(is.na(x))) {
    return(NA)
  } else {
    return(meansd(x, na.rm=TRUE)[2])
  }
}

median2 <- function(x) {
  if (all(is.na(x))) {
    return(NA)
  } else {
    return(medianq1q3(x, na.rm=TRUE)[1])
  }
}

p25_2 <- function(x) {
  if (all(is.na(x))) {
    return(NA)
  } else {
    return(medianq1q3(x, na.rm=TRUE)[2])
  }
}

p75_2 <- function(x) {
  if (all(is.na(x))) {
    return(NA)
  } else {
    return(medianq1q3(x, na.rm=TRUE)[3])
  }
}