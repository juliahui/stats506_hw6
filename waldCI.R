waldCI <- setClass("waldCI", slots = c(conf_lvl = "numeric", mean = "numeric",
                                       se = "numeric", lower = "numeric", 
                                       upper = "numeric"))

waldCI_constructor <- function(conf_lvl, mean = NULL, se = NULL, 
                               lower = NULL, upper = NULL) {
  z_score <- qnorm(1 - (1 - conf_lvl) / 2)
  #if take lower/upper -> lower/upper not null
  if(!is.null(lower) & !is.null(upper)) {
    mean <- (lower + upper) / 2
    se <- (upper - lower) / (2 * z_score)
  }
  #take in mean/se pair -> mean and se not null
  else if(!is.null(mean) & !is.null(se)) {
    lower <- mean - (z_score * se)
    upper <- mean + (z_score * se)
  } else { #didn't input a valid pair
    stop(paste("Input must be mean/se pair or lower bound/upper bound pair"))
  }
  
  return(new("waldCI", conf_lvl = conf_lvl, mean = mean, se = se, 
             lower = lower, upper = upper)) 
}

#negative standard error, lb > ub, inf bounds, invalid use of the setters
#using stop(paste()) -> wrong error message shown in part c, change to vector
#of error messages instead
setValidity("waldCI", function(object) {
  #https://www.gastonsanchez.com/R-for-strings/02-characters.html
  #note: using error_messages[1] etc showed NAs, just append instead
  error_messages <- character(0) 
  
  if(object@conf_lvl <= 0 | object@conf_lvl >= 1) {
    error_messages <- c(error_messages,
                        "Confidence level must be between 0 and 1")
  }
  
  if(object@lower > object@upper) {
    error_messages <- c(error_messages, 
                        "Lower bound must be less than upper bound")
  }
  
  if(object@se < 0) {
    error_messages <- c(error_messages,"Standard error must be nonnegative")
  }
  
  if(is.infinite(object@lower) | is.infinite(object@upper)) {
    error_messages <- c(error_messages, 
                        "Confidence interval bounds must be finite")
  }
  
  if(length(error_messages) == 0) {
    return(TRUE)
  } else {
    return(error_messages)
  }
  
})

setMethod("show", "waldCI", 
          function(object) {
            cat("Confidence interval: (", object@lower, ", ", 
                object@upper, ")", "\n", sep = "")
            return(invisible(object))
          })

#accessors: level, sterr, mean, lb, ub
setGeneric("level", function(object) {
  standardGeneric("level")
})
setMethod("level", "waldCI", function(object) {
  return(slot(object, "conf_lvl"))
})

setGeneric("sterr", function(object) {
  standardGeneric("sterr")
})
setMethod("sterr", "waldCI", function(object) {
  return(slot(object, "se"))
})

#base R has mean func
setMethod("mean", "waldCI", function(x, ...) {
  return(slot(x, "mean"))
})

setGeneric("lb", function(object) {
  standardGeneric("lb")
})
setMethod("lb", "waldCI", function(object) {
  return(slot(object, "lower"))
})

setGeneric("ub", function(object) {
  standardGeneric("ub")
})
setMethod("ub", "waldCI", function(object) {
  return(slot(object, "upper"))
})


#setters: level, sterr, mean, lb, ub, validate with waldCI
setGeneric("level<-", function(object, value) {
  standardGeneric("level<-")
})
setMethod("level<-", "waldCI", function(object, value) {
  object@conf_lvl <- value
  #have to change everything else; didn't change before -> invalid intervals
  z <- qnorm(1 - (1 - value) / 2)
  #mean, se don't change if conf lvl changes
  object@lower <- object@mean - (z * object@se)
  object@upper <- object@mean + (z * object@se)
  validObject(object)
  return(object)
})

setGeneric("sterr<-", function(object, value) {
  standardGeneric("sterr<-")
})
setMethod("sterr<-", "waldCI", function(object, value) {
  object@se <- value
  z <- qnorm(1 - (1 - object@conf_lvl) / 2)
  object@lower <- object@mean - (z * value)
  object@upper <- object@mean + (z * value)
  validObject(object)
  return(object)
})

setGeneric("mean<-", function(object, value) {
  standardGeneric("mean<-")
})
setMethod("mean<-", "waldCI", function(object, value) {
  object@mean <- value
  z <- qnorm(1 - (1 - object@conf_lvl) / 2)
  object@lower <- value - (z * object@se)
  object@upper <- value + (z * object@se)
  validObject(object)
  return(object)
})

setGeneric("lb<-", function(object, value) {
  standardGeneric("lb<-")
})
setMethod("lb<-", "waldCI", function(object, value) {
  object@lower <- value
  z <- qnorm(1 - (1 - object@conf_lvl) / 2)
  object@mean <- (value + object@upper) / 2
  object@se <- (object@upper - value) / (2 * z)
  validObject(object)
  return(object)
})

setGeneric("ub<-", function(object, value) {
  standardGeneric("ub<-")
})
setMethod("ub<-", "waldCI", function(object, value) {
  object@upper <- value
  z <- qnorm(1 - (1 - object@conf_lvl) / 2)
  object@mean <- (object@lower + value) / 2
  object@se <- (value - object@lower) / (2 * z)
  validObject(object)
  return(object)
})


setGeneric("contains", function(object, value) {
  standardGeneric("contains")
})
setMethod("contains", "waldCI", function(object, value) {
  return(value >= object@lower & value <= object@upper)
})



setGeneric("overlap", function(object1, object2) {
  standardGeneric("overlap")
})
#https://www.rdocumentation.org/packages/methods/versions/3.6.2/topics/setMethod
setMethod("overlap", signature("waldCI", "waldCI"), 
          function(object1, object2) {
            return((object1@lower <= object2@upper) & 
                     (object2@lower <= object1@upper))
          })



setGeneric("as.numeric")
setMethod("as.numeric", "waldCI", function(x, ...) {
  return(c(x@lower, x@upper))
})


setGeneric("transformCI", function(object, func) {
  standardGeneric("transformCI")
})
#check later
#assuming just monotonic increasing/decreasing, not strictly ->
#increasing: x <= y -> f(x) <= f(y); decreasing: x <= y -> f(x) >= f(y) 
#to enforce monotonicity of function: give error if not monotonic
setMethod("transformCI", signature("waldCI", "function"), 
          function(object, func) {
            #check monotonicity by getting function values + checking if the difference
            #is always pos/zero or neg/zero (idea from um gpt)  
            #https://www.rdocumentation.org/packages/base/versions/3.6.2/topics/seq
            #check 1000 points starting from the lower bound and 
            #ending at the upper bound
            checkpoints <- seq(from = object@lower, to = object@upper, length.out = 1000)
            differences <- diff(func(checkpoints))
            #monotonic increasing: all the diff should be pos/0, diff < 0: T = 1/F = 0,
            #sum should be 0 if they're all nonnegative differences
            #decreasing: same idea just diff > 0
            #if both not == 0, then there's an increase and decrease -> not monotonic
            if(!(sum(differences < 0) == 0) && !(sum(differences > 0) == 0)) {
              stop(paste("Function must be monotonic"))
            }
            
            transformed_bounds <- c(func(object@lower), func(object@upper))
            return(waldCI_constructor(conf_lvl = object@conf_lvl, 
                                      lower = min(transformed_bounds), 
                                      upper = max(transformed_bounds)))
          })