# Use the location of this file as the working directory

  setwd(dirname(rstudioapi::getSourceEditorContext()$path))

# MARKET CHARACTERISTICS
  
  # demand: q = a - bp
  a <- 800
  b <- 200
  demand <- function(price){
    return(a - b*price)
  }

  # discount rate
  r <- 0.05

  # marginal cost (mgc)
  # pre_mgc <- infinity  # pre-innovation mgc (= price before innovation)
  post_mgc <- 1 # post-innovation mgc
  
  # innovation cost parameter
  theR <- (1/b) * ((a-b*post_mgc)/2)^2 * (1/r)
  
# AFTER PATENT EXPIRATION
  
  # market surplus
  after <- integrate(demand, lower = post_mgc, upper = a/b)$value
  
  # discounted market surplus
  disc_after <- function(t){
    exp(-r*t)*after
  }

output <- matrix(nrow = 0, ncol = 10) 
  
for (i in 0:40){  

  # PATENT LENGTH (between zero and infinity) 
    L <- i
    
  newrow <- numeric()
  
  for (j in seq(0.1, 1, 0.1)){  
    
    # PATENT BREADTH (between zero and one)
      w <- j
       
    # BEFORE PATENT EXPIRATION
      
      # competitors
      m <- max(1, (a-b*post_mgc)/sqrt(b*w*theR) * sqrt((1-exp(-r*L))/r) - 1)
      
      # patent owner's profit
      profit <- function(firms){
        return((1/b) * ((a-b*post_mgc)/(firms+1))^2)
      }
      
      # discounted patent owner's profit
      disc_profit <- function(t){
        exp(-r*t)*profit(m)
      }
      
      # price 
      pw <- post_mgc * m/(m+1) + (a/b) * 1/(m+1)
      
      # market surplus
      before <- integrate(demand, lower = pw, upper = a/b)$value + m*profit(m)
      
      # discounted market surplus
      disc_before <- function(t){
        exp(-r*t)*before
      }
  
    # INNOVATOR'S DECISION
      P <- integrate(disc_profit, lower = 0, upper = L)$value
      alpha <- P/theR
       
    # SOCIAL WELFARE
      S_before <- integrate(disc_before, lower = 0, upper = L)$value
      S_after <- integrate(disc_after, lower = L, upper = Inf)$value
      S <- alpha * (S_before + S_after) - (1/2) * theR * alpha^2
     
    newrow <- c(newrow,S)
    
  }
    
  output <- rbind(output,newrow)
    
}

# ANALYSE THESE PLOTS  

#plot(seq(0.1, 1, 0.1), output[41,],
#     type = "l", bty = "L",
#     main = "Simulation results", 
#     ylab = "Social welfare",
#     xlab = "Patent breadth",
#     xlim = c(0, 1.1),
#     ylim = c(0,9000))
#text(1, output[41,10], paste("T =", 40), pos = 4)
#for (i in 1:40){
#  lines(seq(0.1, 1, 0.1), output[i,], type = "l")
#}
#for (i in seq(1,35,5)){
#  text(1, output[i,10], paste("T =", i-1), pos = 4)
#}

jpeg('broad1.png', width = 720*1.618, height = 720)
plot(0:40, output[,10],
     type = "l", bty = "L",
     main = "Simulation results", 
     ylab = "Social welfare",
     xlab = "Patent length",
     xlim = c(0, 44),
     ylim = c(0,9000))
text(40, output[41,10], paste("w =", 1), pos = 4)
for (i in 1:9){
  lines(0:40, output[,i], type = "l")
}
for (i in 1:8){
  text(40, output[41,i], paste("w =", i*0.1), pos = 4)
}
dev.off()
