##################################################

terms <- c("Statistics", "Population", "Census", "Sample", "Sample Size", "Dimensions", "Location", "Tendencies", "Spread",
           "Dispersion", "Shape", "Height", "Width", "Extremes", "Quantiles", "Percentiles", "Mean", "Median", "Mode", 
           "Weighted Mean", "Trimmed Mean", "Range", "Interquartile Range", "Variance", "Deviation", "Uniform", "Symmentric", "Skewed")

# Data Concepts
defineStatistics = "Statistics (as opposed to statistics) is the science of gathering, organizing, analyzing and interpreting numerical and categorical information."
definePopulation ="A population (of size N) is a group of individuals, objects, or items one wishes to understand better, particularly characteristics from which observations are taken for statistical measurement. Population data is the complete collection of information from all individuals or subjects in a study. In Sets, the population is comparable to the universal set."
defineSample = "A sample of size n is a partial collection of information for only some individuals or subjects of interest in a given study instead of a census of a population of size N."
defineSampleSize = "The sample size is the number of observations that constitute the sample. Whereas the size of the population is denoted by the capital letter N, the size of the sample is denoted by the lowercase letter n. Hence, n<<N, and usually n<N as Nmaybe unknown or significantly large."

defined <- c(defineStatistics,definePopulation,defineSample,defineSampleSize)

# Data Characteristics
defineDimensions = "The height of the data is the count of observations recorded for each attribute, the number of instances with the data set. The width of the data is the count of attributable variables (explanatory and extraneous), the number of attributable variables in the data frame."
defineLocation = "Location within a distribution is a specific value within the data domain, such as the extremes: minimum and maximum, deciles (partitions of the data’s domain containing 10% of the data in each subinterval), and quartiles (partitions of the data’s domain containing 25% of the data in each subinterval)."
defineTendencies = "A measure of a characteristic that clusters around a central value, using the data to estimate the central tendency, is called an average; there are three common measures: the mode, median and mean."
defineSpread = "The data's spread is the data span as measured by the range or interquartile range."
defineDispersion = "The dispersion of distribution indicates how the data values are distributed, and it measures dispersion or variability within a group of values."
defineShape = "Another characteristic of the data distribution is the shape—is the data mound-shaped or bell-shaped? Is it symmetric or skewed?"

defined <- c(defined,defineDimensions,defineLocation,defineTendencies,defineSpread,defineDispersion,defineShape)

# Dimensions
defineHeight = "The height of the data is the count of observations recorded for each attribute, the number of instances with the data set."
defineWidth = "The width of the data is the count of attributable variables (explanatory and extraneous), the number of attributable variables in the data frame."

defined <- c(defined,defineHeight,defineWidth)

# Locations
defineExtremes = "Minimum and Maximum"
defineMinimum = "The smallest of the observed data."
defineMaximum = "The largest of the observed data"
defineMedian = "The middle of the ordered values - The second quartile (Q2) is a value such that 50% of the values observed are less than or equal to this value."
defineQuartiles = "A value such that a given quartile of the observed values lies to the left (is less than or equal to) the stated value."
defineQ1 = "The first quartile (Q1) is a value such that 25% of the observed values are less than or equal to this value."
defineQ3 = "The third quartile (Q3) is a value such that 75% of the observed values are less than or equal to this value."
defineOutliers = "Outliers are data within a distribution of the data but outside the overall pattern (cluster) of the graph; that is, extreme values that can distort the interpretation of the data by creating misleading statistics."
definePercentile = "A value such that a given percentage of the observed values lie to the left (are less than or equal to) the stated value. "

defined <- c(defined,defineExtremes, defineMinimum, defineMaximum, defineMedian, defineQuartiles, defineQ1, defineQ3, defineOutliers, definePercentile)

# Tendencies
defineMode = ""
defineMean = ""
defineWeightedMean = ""
defineFrequency = ""
defineRelativeFrequency = ""
defineRate = ""

# Spread
defineRange = ""
defineInterquariteRange = ""

# Dispersion
defineVariance = ""
defineDeviation = ""

# Shape
defineUniform = ""
defineBellShaped = ""
defineSymmetric = ""
defineSkew = ""

# All Terms and Definitions
terms <- c(termsDataConcepts,termsCharacteristics)
definitions <- c(definitionsDataConcepts,definitionsCharacteristics)

##################################################
# HANDLERS
# Terms
get_term <- function(input,output,session){
  term <- ""
  renderText({
    if(input$nextPage - input$previousPage > 0){
      term <- terms[input$nextPage + input$previousPage]
    }  
  })
}

define_term <- function(input,output,session){
  renderText({
    term <- terms[input$nextPage - input$previousPage]
    defined[terms == term]
  })
}

