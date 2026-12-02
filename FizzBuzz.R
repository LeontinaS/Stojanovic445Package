#' FizzBuzz function
#'
#' This function takes an integer n and returns a vector of strings based on
#' the FizzBuzz game rules. If the number is divisble by 3 and 5 it returns
#' "Fizz-Buzz", if it is only divisible by 3 it returns "Fizz", if it is only
#' divisible by 5 it returns "Buzz", and if it is not divisible by either 3 or
#' 5 it returns the number itself.
#'
#'
#' @param n the number of elements to generate
#' @return vector of strings based on the FizzBuzz game rules
#' @examples
#' FizzBuzz(15)
#' @export


FizzBuzz <- function(n)
{
  if(is.infinite(n)) #checks if n is infinite
  {
    stop("n cannot be infinite") #stops the function and returns an error message
  }
  if(n < 0) #checks if n is less than 0
  {
    stop("n must be a positive integer") #stops the function and returns an error message
  }
  if(n == 0) {
    stop("n cannot be zero") #stops the function and returns an error message
  }
  output <- 1:n #creates a vector for n elements

  for(i in output) #loops trough for elements from 1 to n
  {
    #if i is divisible with 3 and 5 print Fizz-Buzz
    if(i %% 3 == 0 & i %% 5 == 0) output[i] <- 'Fizz-Buzz'
    #if i is divisible with 3 and not 5 print Fizz
    if(i %% 3 == 0 & i %% 5 != 0) output[i] <- 'Fizz'
    #if i is divisible with 5 and not 3 print Buzz
    if(i %% 3 != 0 & i %% 5 == 0) output[i] <- 'Buzz'
    #if i is not divisible with either 3 nor 5 print i
    if(i %% 3 != 0 & i %% 5 != 0) output[i] <- i
  }
  return(output) # returns an output
}
