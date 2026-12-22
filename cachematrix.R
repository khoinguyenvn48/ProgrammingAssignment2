## These two functions cache the inverse of a matrix, so that it is computed
## only once and then looked up for as long as the matrix does not change.
##
## Example:
##   cm <- makeCacheMatrix(matrix(c(2, 1, 1, 3), 2, 2))
##   cacheSolve(cm)   # computes the inverse
##   cacheSolve(cm)   # prints "getting cached data" and returns the cached one

## makeCacheMatrix creates a special "matrix" object: a list of functions that
## set and get the matrix, and set and get its cached inverse. Setting a new
## matrix clears the cached inverse.

makeCacheMatrix <- function(x = matrix()) {
        inv <- NULL
        set <- function(y) {
                x <<- y
                inv <<- NULL
        }
        get <- function() x
        setinverse <- function(inverse) inv <<- inverse
        getinverse <- function() inv
        list(set = set, get = get,
             setinverse = setinverse,
             getinverse = getinverse)
}


## cacheSolve returns the inverse of the special "matrix" made by
## makeCacheMatrix. If the inverse is already cached it is returned directly;
## otherwise it is computed with solve() and stored in the cache.
## The matrix is assumed to be invertible.

cacheSolve <- function(x, ...) {
        inv <- x$getinverse()
        if (!is.null(inv)) {
                message("getting cached data")
                return(inv)
        }
        data <- x$get()
        inv <- solve(data, ...)
        x$setinverse(inv)
        inv
}
