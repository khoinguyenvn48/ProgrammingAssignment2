## These two functions cache the inverse of a matrix, so that it is computed
## only once and then looked up for as long as the matrix does not change.

## makeCacheMatrix creates a special "matrix" object: a list of functions that
## set and get the matrix, and set and get its cached inverse.

makeCacheMatrix <- function(x = matrix()) {
        inv <- NULL
        set <- function(y) {
                x <<- y
                inv <<- NULL    # the matrix changed, so clear the old inverse
        }
        get <- function() x
        setinverse <- function(inverse) inv <<- inverse
        getinverse <- function() inv
        list(set = set, get = get,
             setinverse = setinverse,
             getinverse = getinverse)
}


## cacheSolve returns the inverse of the special "matrix" created by
## makeCacheMatrix. If the inverse is already cached, it is returned directly;
## otherwise it is computed with solve() and stored in the cache.

cacheSolve <- function(x, ...) {
        ## Return a matrix that is the inverse of 'x'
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
