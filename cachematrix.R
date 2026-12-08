## makeCacheMatrix: Creates a special matrix object, i.e., list of functions that can store a matrix and catch it's inverse
makeCacheMatrix <- function(x = matrix()) {
         inv <- NULL 

         set <- function(y) {
                 x <<- y
                 inv <<- NULL 
                 }

         get <- function() x

         setinverse <- function(inverse) inv <<- inverse

         getinverse <- function() inv 

         list(set = set,
              get = get,
              setinverse = setinverse,
              getinverse = getinverse)
         }
#CacheSolve: returns the inverse of the special matrix object created by makeCacheMatrix.
#If the inverse is already cached, it is retrieved from the cache instead of being recomputed assuming the matrix has not changed. 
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
