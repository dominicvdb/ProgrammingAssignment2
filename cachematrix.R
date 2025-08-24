## Put comments here that give an overall description of what your
## functions do

## These functions work together to create a matrix that can cache its inverse
## to avoid repeated expensive computations. makeCacheMatrix creates a special
## matrix object with caching capability, and cacheSolve computes or retrieves
## the cached inverse of that matrix.

## Write a short comment describing this function

## This function creates a special "matrix" object that can cache its inverse.
## It returns a list of functions to set/get the matrix and set/get the inverse.

makeCacheMatrix <- function(x = matrix()) {
    inv <- NULL
    
    # Function to set the matrix
    set <- function(y) {
        x <<- y
        inv <<- NULL  # Reset the inverse when matrix changes
    }
    
    # Function to get the matrix
    get <- function() x
    
    # Function to set the inverse
    setinverse <- function(inverse) inv <<- inverse
    
    # Function to get the inverse
    getinverse <- function() inv
    
    # Return a list of the four functions
    list(set = set, 
         get = get,
         setinverse = setinverse,
         getinverse = getinverse)
}

## Write a short comment describing this function

## This function computes the inverse of the special "matrix" created by makeCacheMatrix.
## If the inverse has already been calculated, it retrieves it from cache.
## Otherwise, it calculates the inverse and stores it in the cache.

cacheSolve <- function(x, ...) {
    # Get the cached inverse
    inv <- x$getinverse()
    
    # Check if inverse is already cached
    if(!is.null(inv)) {
        message("getting cached data")
        return(inv)
    }
    
    # Get the matrix data
    data <- x$get()
    
    # Calculate the inverse using solve function
    inv <- solve(data, ...)
    
    # Store the inverse in cache
    x$setinverse(inv)
    
    ## Return a matrix that is the inverse of 'x'
    inv
}