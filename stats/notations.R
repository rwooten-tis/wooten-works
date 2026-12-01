
################################################
# Expressions
  expressX1 = expression(bolditalic(x[1]))
  expressX2 = expression(bolditalic(x[2]))
  expressX3 = expression(bolditalic(x[3]))
  expressX4 = expression(bolditalic(x[4]))
  expressX5 = expression(bolditalic(x[5]))
  expressX <- c(expressX1,expressX2,expressX3,expressX4,expressX5)
  
  expressXbar = expression(bolditalic(bar(x)))
  expressX1bar = expression(bolditalic(bar(x)[1]))
  expressX2bar = expression(bolditalic(bar(x)[2]))
  expressX3bar = expression(bolditalic(bar(x)[3]))
  expressX4bar = expression(bolditalic(bar(x)[4]))
  expressX5bar = expression(bolditalic(bar(x)[5]))
  
  expressXbatbar = expression(bolditalic(bar(bar(x))))
  
  expressSST = expression(bolditalic(SST == sum((x[i*j]-bar(bar(X)))^2),from = "i=1", to = N))
  expressSSG = expression(bolditalic(SSG == sum(n[i]*((bar(x)[i]-bar(bar(X)))^2),from = "i=1", to = k)))
  expressSSE = expression(bolditalic(SSE == sum(sum(((x[i*j]-bar(X)[j])^2)),from = "i=1", to = n[i]),from = 1, to = k))
  
  expressnuT = expression(bolditalic(nu["T"] == sum(n[i],from="i=1",to=k)))
  expressnuE = expression(bolditalic(nu[E] == sum(n[i],from="i=1",to=k) - k))
  expressnuG = expression(bolditalic(nu[G] == k - 1))
  
  expressF = expression(bolditalic(F == frac(frac(SSG,nu[G]),frac(SSE,nu[E]))))
  ############################################################################
  expressSLRModel = expression(bolditalic(paste(y == beta[0]+beta[1]*x)))
  expressSLRObserved = expression(bolditalic(paste(y[i] == beta[0]+beta[1]*x[i]+epsilon[i])))
  expressSLRError = expression(bolditalic(paste(epsilon[i] == y[i] -(beta[0]+beta[1]*x[i]))))
  expressSLRSSE = expression(bolditalic(paste(sum(epsilon[i]^2,from="i=1",to=n) == sum((y[i] -(beta[0]+beta[1]*x[i]))^2,from="i=1",to=n))))
  expressSLRYhat = expression(bolditalic(paste(hat(y)[i] == b[0]+b[1]*x[i])))
  expressYbar = expression(bolditalic(paste(bar(y) == frac(sum(y[i],from="i=1",from=n),n) )))
  expressx1 = expression(bolditalic(x[1]))
  expressx2 = expression(bolditalic(x[2]))
  expressx3 = expression(bolditalic(x[3]))
  expressSLRSSE = expression(bolditalic(paste(sum(epsilon[i]^2,from="i=1",to=n) == sum((y[i] -(beta[0]+beta[1]*x[i]))^2,from="i=1",to=n))))
  expressSLRQ = expression(bolditalic(paste(Q== sum((y[i] - beta[0] - beta[1]*x[i])^2,from="i=1",to=n))))
  expressSLRQB0 = expression(bolditalic(paste(frac(paste("   ",Q,sep=""),paste("   ",beta[0],sep=""))== 2* sum((y[i] - beta[0] - beta[1]*x[i])*(-1),from="i=1",to=n))))
  expressQ1 = expression(bolditalic(paste(frac(paste("   ",Q,sep=""),paste("   ",beta[0],sep=""))== 2* sum((y[i] - hat(beta)[0] - hat(beta)[1]*x[i])*(-1),from="i=1",to=n))))
  expressQ2 = expression(bolditalic(paste(frac(paste("   ",Q,sep=""),paste("   ",beta[1],sep=""))== 2* sum((y[i] - hat(beta)[0] - hat(beta)[1]*x[i])*(-x[i]),from="i=1",to=n))))
  
  
  
  
  
  denote_term <- function(input,output,session){
    renderPlot({
      term <- terms[input$nextPage - input$previousPage]
      plot(0,0,axes=FALSE,xlab="",ylab=0)
      text(0,0,code(paste("express", term, sep="")))
    })
  }