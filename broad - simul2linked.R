# Use the location of this file as the working directory

  setwd(dirname(rstudioapi::getSourceEditorContext()$path))

# MARKET CHARACTERISTICS
  
  # demand1: q1 = a1 - b1p1
  a1 <- 900
  b1 <- 100
  demand1 <- function(price1){
    return(a1 - b1*price1)
  }

  # demand2: q2 = a2 - b2p2
  a2 <- 800
  b2 <- 200
  demand2 <- function(price2){
    return(a2 - b2*price2)
  }

  # discount rate
  r <- 0.05
  
  # marginal cost (mgc1)
  # pre_mgc <- infinity  # pre-innovation mgc1 (= price1 before innovation)
  post_mgc1 <- 2 # post-innovation mgc1
  
  # marginal cost (mgc2)
  # pre_mgc <- infinity  # pre-innovation mgc2 (= price2 before innovation)
  post_mgc2 <- 1 # post-innovation mgc2
  
  # innovation cost parameter 1
  theR1 <- (1/b1) * ((a1-b1*post_mgc1)/2)^2 * (1/r)
  
  # innovation cost parameter 2
  theR2 <- (1/b2) * ((a2-b2*post_mgc2)/2)^2 * (1/r)
  
# AFTER PATENT EXPIRATION
  
  # market surplus 1
  after1 <- integrate(demand1, lower = post_mgc1, upper = a1/b1)$value

  # market surplus 2
  after2 <- integrate(demand2, lower = post_mgc2, upper = a2/b2)$value
  
  # discounted market surplus 1
  disc_after1 <- function(t){
    exp(-r*t)*after1
  }

  # discounted market surplus 2
  disc_after2 <- function(t){
    exp(-r*t)*after2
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
      
      # competitors in market 1
      m1 <- max(1, (a1-b1*post_mgc1)/sqrt(b1*w*theR1) * sqrt((1-exp(-r*L))/r) - 1)
      
      # competitors in market 2
      m2 <- max(1, (a2-b2*post_mgc2)/sqrt(b2*w*theR2) * sqrt((1-exp(-r*L))/r) - 1)
      
      # patent1 owner's profit
      profit1 <- function(firms1){
        return((1/b1) * ((a1-b1*post_mgc1)/(firms1+1))^2)
      }
      
      # patent2 owner's profit
      profit2 <- function(firms2){
        return((1/b2) * ((a2-b2*post_mgc2)/(firms2+1))^2)
      }
      
      # discounted patent1 owner's profit
      disc_profit1 <- function(t){
        exp(-r*t)*profit1(m1)
      }

      # discounted patent2 owner's profit
      disc_profit2 <- function(t){
        exp(-r*t)*profit2(m2)
      }
      
      # price 1
      pw1 <- post_mgc1 * m1/(m1+1) + (a1/b1) * 1/(m1+1)
      
      # price 2
      pw2 <- post_mgc2 * m2/(m2+1) + (a2/b2) * 1/(m2+1)
      
      # market surplus 1
      before1 <- integrate(demand1, lower = pw1, upper = a1/b1)$value + m1*profit1(m1)

      # market surplus 2
      before2 <- integrate(demand2, lower = pw2, upper = a2/b2)$value + m2*profit2(m2)
      
      # discounted market surplus 1
      disc_before1 <- function(t){
        exp(-r*t)*before1
      }

      # discounted market surplus 2
      disc_before2 <- function(t){
        exp(-r*t)*before2
      }
      
    # INNOVATOR 1'S DECISION
      P1 <- integrate(disc_profit1, lower = 0, upper = L)$value
      alpha1 <- P1/theR1

    # INNOVATOR 2'S DECISION
      P2 <- integrate(disc_profit2, lower = 0, upper = L)$value
      alpha2 <- alpha1 * P2/theR2
      
      # SOCIAL WELFARE
      S10_before <- integrate(disc_before1, lower = 0, upper = L)$value
      S10_after <- integrate(disc_after1, lower = L, upper = Inf)$value
      S11_before <- integrate(disc_before2, lower = 0, upper = L)$value + S10_before
      S11_after <- integrate(disc_after2, lower = L, upper = Inf)$value + S10_after 
      pS10 <- (alpha1 - alpha1 * alpha2) * (S10_before + S10_after)
      pS11 <- alpha1 * alpha2 * (S11_before + S11_after)
      C1 <- (1/2) * theR1 * alpha1^2
      C2 <- (1/2) * theR2 * alpha2^2
      welfare <- pS10 + pS11 - C1 - C2
      
    newrow <- c(newrow,welfare)
    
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
#     ylim = c(0,35000))
#text(1, output[41,10], paste("T =", 40), pos = 4)
#for (i in 1:40){
#  lines(seq(0.1, 1, 0.1), output[i,], type = "l")
#}
#for (i in seq(1,35,5)){
#  text(1, output[i,10], paste("T =", i-1), pos = 4)
#}

jpeg('broad2linked.png', width = 720*1.618, height = 720)
plot(0:40, output[,10],
     type = "l", bty = "L",
     main = "Simulation results", 
     ylab = "Social welfare",
     xlab = "Patent length",
     xlim = c(0, 44),
     ylim = c(0,35000))
text(40, output[41,10], paste("w =", 1), pos = 4)
for (i in 1:9){
  lines(0:40, output[,i], type = "l")
}
for (i in 1:8){
  text(40, output[41,i], paste("w =", i*0.1), pos = 4)
}
dev.off()
