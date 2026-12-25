set.seed(20261225)
N <- 500
S <- matrix(.3,3,3); diag(S) <- 1
th <- matrix(rnorm(N*3),N,3) %*% chol(S)
gen_item <- function(t, a=1.8, b=c(-1.5,-.5,.5,1.5)+rnorm(1,0,.3)) {
  rowSums(sapply(b, function(bk) runif(length(t)) < plogis(a*(t-bk))))
}
X <- data.frame(
  A1=gen_item(th[,1]),A2=gen_item(th[,1]),A3=gen_item(th[,1]),A4=gen_item(th[,1]),
  B1=gen_item(th[,2]),B2=gen_item(th[,2]),B3=gen_item(th[,2]),
  B4=gen_item(th[,1]),               # pertenece en realidad a A
  C1=gen_item(th[,3]),C2=4-gen_item(th[,3]),C3=gen_item(th[,3]),C4=gen_item(th[,3]))
ab <- sort(sample(N,20))
for (i in ab) X[i,] <- sample(0:4,12,TRUE)   # respuestas al azar
X <- cbind(ID=sprintf("P%03d",1:N), aberrant=as.integer(seq_len(N) %in% ab), sex=sample(c("male","female"),N,TRUE),
           weight=sample(1:3,N,TRUE,prob=c(.6,.3,.1)), X)
write.csv(X,"data/mokkenlab_sim_subscales.csv",row.names=FALSE)
writeLines(X$ID[ab],"/tmp/ab1.txt")
# dicotómico
M <- 400; t <- rnorm(M); b <- seq(-2,2,length=10)
D <- sapply(b,function(bj) as.integer(runif(M)<plogis(2*(t-bj))))
colnames(D) <- sprintf("D%02d",1:10)
ab2 <- sort(sample(M,15))
for (i in ab2){ k<-sum(D[i,]); D[i,] <- 0; if(k>0) D[i,(11-k):10] <- 1 }  # patrón de Guttman invertido
D <- data.frame(ID=sprintf("Q%03d",1:M), aberrant=as.integer(seq_len(M) %in% ab2), D)
write.csv(D,"data/mokkenlab_sim_personfit.csv",row.names=FALSE)
writeLines(D$ID[ab2],"/tmp/ab2.txt")
