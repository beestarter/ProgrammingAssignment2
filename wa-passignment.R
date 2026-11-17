

    # This function creates a special "matrix" object that can cache its inverse.
    makeCacheMatrix <- function(x = matrix()) {
            m <- NULL
            set <- function(y) {
                    if (!is.matrix(y)) stop("Input must be a matrix.")
                    x <<- y
                    m <<- NULL
            }
            get <- function() x
            setinv <- function(inv) m <<- inv
            getinv <- function() m
            list(set = set, get = get,
                 setinv = setinv,
                 getinv = getinv)
    }
# The following function calculates the inverse of the special "matrix"
# created with the above function. However, it first checks to see if the
# inverse has already been calculated. If so, it `get`s the inverse from the
# cache and skips the computation. Otherwise, it calculates the inverse of
# the data and sets the value of the inverse in the cache via the `setinv`
# function.

    cacheSolve <- function(x, ...) {
            m <- x$getinv()
            if(!is.null(m)) {
                    message("getting cached data")
                    return(m)
            }
            data <- x$get()
            m <- solve(data, ...)
            x$setinv(m)
            m
    }