##' paste with separate handling of unique factor
##'
##' A wrapper for paste0 with an exeptional behaviour if a single factor, let's
##' call it 'f', is given among the ...-arguments. If the result of pasting
##' levels(f) instead of f is interpretable as new levels of f (having the same
##' length), then a factor with these new levels is returned.
##' @param ... one or more R objects, to be converted into character
##'     vectors. Note
##' @param sep character, passed to paste
##' @param collapse character, passed to paste
##' @param recycle0 logical, passed to paste
##' @examples
##' x <- "_q_"
##' glue("foo", x, sep = ":")
##' z <- factor(LETTERS[c(1,1,1,2,3,3,4)])
##' (z2 <- glue("foo", z, x, sep = " ~ "))
##' table(z2, z)
##' @export
glue <- function(..., sep = "", collapse = NULL, recycle0 = FALSE){
    dots <- list(...)
    t <- which(unlist(lapply(dots, is.factor)))
    dots$sep <- sep
    dots$collapse <- collapse
    dots$recycle0 <- recycle0
    default <- do.call(what = "paste", args = dots)
    if(length(t) == 1){
        dots2 <- dots
        the_factor <- dots2[[t]]
        old_levels <- levels(the_factor)
        dots2[[t]] <- old_levels
        new_levels <- do.call(what = "paste", args = dots2)
        if(length(new_levels) == length(old_levels)){
            levels(the_factor) <- new_levels
            the_factor
        } else default
    } else default
}
