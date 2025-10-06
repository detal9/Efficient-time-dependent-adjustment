##### Packages ####
require(truncnorm);
require(ltmle);


##### Set parameters ####
n = 1000;
nrep = 10000; 
estim = matrix(NA, nrow = nrep, ncol = 24);


#### Simulation ####
set.seed(8391319);
for(i in 1:nrep){
  Z01 = rtruncnorm(n, a = -2, b = 2);
  Z02 = Z01 + rtruncnorm(n, a = -2, b = 2);
  A0 = rbinom(n, 1, plogis(Z01));
  Z11 = A0 + Z02 + rtruncnorm(n, a = -2, b = 2);
  Z12 = Z11 + rtruncnorm(n, a = -2, b = 2);
  A1 = rbinom(n, 1, plogis(Z02 + A0 + Z11));
  Y = A1 + A0 + Z12 + rtruncnorm(n, a = -2, b = 2);
  ds = data.frame(Z01, Z02, A0, Z11, Z12, A1, Y);
  
  ### Z01; Z11, A0, Z01
  Qform = c("Q.kplus1 ~ A0 + Z01", "Q.kplus1 ~ A1 + Z11 + A0 + Z01");
  names(Qform) = c("Z11", "Y");
  estim[i,1] = suppressWarnings(suppressMessages(
                 ltmle(data = ds, 
                 Anodes = c("A0", "A1"), Lnodes = c("Z01", "Z02", "Z11", "Z12"),
                 Ynodes = "Y", survivalOutcome = FALSE,
                 Qform = Qform,
                 gform = c("A0 ~ Z01", "A1 ~ Z11 + A0 + Z01"),
                 abar = c(1,1),
                 SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  ### Z01; Z12, A0, Z01
  Qform = c("Q.kplus1 ~ A0 + Z01", "Q.kplus1 ~ A1 + Z12 + A0 + Z01");
  names(Qform) = c("Z11", "Y");
  estim[i,2] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("Z01", "Z02", "Z11", "Z12"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ Z01", "A1 ~ Z12 + A0 + Z01"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  ### Z01; Z11, Z12, A0, Z01
  Qform = c("Q.kplus1 ~ A0 + Z01", "Q.kplus1 ~ A1 + Z11 + Z12 + A0 + Z01");
  names(Qform) = c("Z11", "Y");
  estim[i,3] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("Z01", "Z02", "Z11", "Z12"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ Z01", "A1 ~ Z11 + Z12 + A0 + Z01"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  ### Z02; Z11, A0, Z02
  Qform = c("Q.kplus1 ~ A0 + Z02", "Q.kplus1 ~ A1 + Z11 + A0 + Z02");
  names(Qform) = c("Z11", "Y");
  estim[i,4] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("Z01", "Z02", "Z11", "Z12"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ Z02", "A1 ~ Z11 + A0 + Z02"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  ### Z02; Z12, A0, Z02
  Qform = c("Q.kplus1 ~ A0 + Z02", "Q.kplus1 ~ A1 + Z12 + A0 + Z02");
  names(Qform) = c("Z11", "Y");
  estim[i,5] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("Z01", "Z02", "Z11", "Z12"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ Z02", "A1 ~ Z12 + A0 + Z02"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  ### Z02; Z11, Z12, A0, Z02
  Qform = c("Q.kplus1 ~ A0 + Z02", "Q.kplus1 ~ A1 + Z11 + Z12 + A0 + Z02");
  names(Qform) = c("Z11", "Y");
  estim[i,6] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("Z01", "Z02", "Z11", "Z12"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ Z02", "A1 ~ Z11 + Z12 + A0 + Z02"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  ### Z01, Z02; Z11, A0, Z01, Z02
  Qform = c("Q.kplus1 ~ A0 + Z01 + Z02", "Q.kplus1 ~ A1 + Z11 + A0 + Z01 + Z02");
  names(Qform) = c("Z11", "Y");
  estim[i,7] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("Z01", "Z02", "Z11", "Z12"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ Z01 + Z02", "A1 ~ Z11 + A0 + Z01 + Z02"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  ### Z01, Z02; Z12, A0, Z01, Z02
  Qform = c("Q.kplus1 ~ A0 + Z01 + Z02", "Q.kplus1 ~ A1 + Z12 + A0 + Z01 + Z02");
  names(Qform) = c("Z11", "Y");
  estim[i,8] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("Z01", "Z02", "Z11", "Z12"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ Z01 + Z02", "A1 ~ Z12 + A0 + Z01 + Z02"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  ### Z01, Z02; Z11, Z12, A0, Z01, Z02
  Qform = c("Q.kplus1 ~ A0 + Z01 + Z02", "Q.kplus1 ~ A1 + Z11 + Z12 + A0 + Z01 + Z02");
  names(Qform) = c("Z11", "Y");
  estim[i,9] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("Z01", "Z02", "Z11", "Z12"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ Z01 + Z02", "A1 ~ Z11 + Z12 + A0 + Z01 + Z02"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  ### Z01; Z11, A0
  Qform = c("Q.kplus1 ~ A0 + Z01", "Q.kplus1 ~ A1 + Z11 + A0");
  names(Qform) = c("Z11", "Y");
  estim[i,10] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("Z01", "Z02", "Z11", "Z12"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ Z01", "A1 ~ Z11 + A0"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  ### Z01; Z12, A0
  Qform = c("Q.kplus1 ~ A0 + Z01", "Q.kplus1 ~ A1 + Z12 + A0");
  names(Qform) = c("Z11", "Y");
  estim[i,11] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("Z01", "Z02", "Z11", "Z12"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ Z01", "A1 ~ Z12 + A0"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  ### Z01; Z11, Z12, A0
  Qform = c("Q.kplus1 ~ A0 + Z01", "Q.kplus1 ~ A1 + Z11 + Z12 + A0");
  names(Qform) = c("Z11", "Y");
  estim[i,12] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("Z01", "Z02", "Z11", "Z12"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ Z01", "A1 ~ Z11 + Z12 + A0"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  ### Z02; Z11, A0
  Qform = c("Q.kplus1 ~ A0 + Z02", "Q.kplus1 ~ A1 + Z11 + A0");
  names(Qform) = c("Z11", "Y");
  estim[i,13] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("Z01", "Z02", "Z11", "Z12"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ Z02", "A1 ~ Z11 + A0"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  ### Z02; Z12, A0
  Qform = c("Q.kplus1 ~ A0 + Z02", "Q.kplus1 ~ A1 + Z12 + A0");
  names(Qform) = c("Z11", "Y");
  estim[i,14] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("Z01", "Z02", "Z11", "Z12"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ Z02", "A1 ~ Z12 + A0"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  ### Z02; Z11, Z12, A0
  Qform = c("Q.kplus1 ~ A0 + Z02", "Q.kplus1 ~ A1 + Z11 + Z12 + A0");
  names(Qform) = c("Z11", "Y");
  estim[i,15] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("Z01", "Z02", "Z11", "Z12"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ Z02", "A1 ~ Z11 + Z12 + A0"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));

  ### Z01, Z02; Z11, A0, Z02
  Qform = c("Q.kplus1 ~ A0 + Z01 + Z02", "Q.kplus1 ~ A1 + Z11 + A0 + Z02");
  names(Qform) = c("Z11", "Y");
  estim[i,16] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("Z01", "Z02", "Z11", "Z12"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ Z01 + Z02", "A1 ~ Z11 + A0 + Z02"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  ### Z01, Z02; Z12, A0, Z02
  Qform = c("Q.kplus1 ~ A0 + Z01 + Z02", "Q.kplus1 ~ A1 + Z12 + A0 + Z02");
  names(Qform) = c("Z11", "Y");
  estim[i,17] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("Z01", "Z02", "Z11", "Z12"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ Z01 + Z02", "A1 ~ Z12 + A0 + Z02"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  ### Z01, Z02; Z11, Z12, A0, Z02
  Qform = c("Q.kplus1 ~ A0 + Z01 + Z02", "Q.kplus1 ~ A1 + Z11 + Z12 + A0 + Z02");
  names(Qform) = c("Z11", "Y");
  estim[i,18] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("Z01", "Z02", "Z11", "Z12"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ Z01 + Z02", "A1 ~ Z11 + Z12 + A0 + Z02"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  ### Z01, Z02; Z11, A0, Z01
  Qform = c("Q.kplus1 ~ A0 + Z01 + Z02", "Q.kplus1 ~ A1 + Z11 + A0 + Z01");
  names(Qform) = c("Z11", "Y");
  estim[i,19] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("Z01", "Z02", "Z11", "Z12"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ Z01 + Z02", "A1 ~ Z11 + A0 + Z01"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  ### Z01, Z02; Z12, A0, Z01
  Qform = c("Q.kplus1 ~ A0 + Z01 + Z02", "Q.kplus1 ~ A1 + Z12 + A0 + Z01");
  names(Qform) = c("Z11", "Y");
  estim[i,20] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("Z01", "Z02", "Z11", "Z12"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ Z01 + Z02", "A1 ~ Z12 + A0 + Z01"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  ### Z01, Z02; Z11, Z12, A0, Z01
  Qform = c("Q.kplus1 ~ A0 + Z01 + Z02", "Q.kplus1 ~ A1 + Z11 + Z12 + A0 + Z01");
  names(Qform) = c("Z11", "Y");
  estim[i,21] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("Z01", "Z02", "Z11", "Z12"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ Z01 + Z02", "A1 ~ Z11 + Z12 + A0 + Z01"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  
  ### Z01, Z02; Z11, A0
  Qform = c("Q.kplus1 ~ A0 + Z01 + Z02", "Q.kplus1 ~ A1 + Z11 + A0");
  names(Qform) = c("Z11", "Y");
  estim[i,22] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("Z01", "Z02", "Z11", "Z12"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ Z01 + Z02", "A1 ~ Z11 + A0"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  ### Z01, Z02; Z12, A0
  Qform = c("Q.kplus1 ~ A0 + Z01 + Z02", "Q.kplus1 ~ A1 + Z12 + A0");
  names(Qform) = c("Z11", "Y");
  estim[i,23] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("Z01", "Z02", "Z11", "Z12"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ Z01 + Z02", "A1 ~ Z12 + A0"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  ### Z01, Z02; Z11, Z12, A0
  Qform = c("Q.kplus1 ~ A0 + Z01 + Z02", "Q.kplus1 ~ A1 + Z11 + Z12 + A0");
  names(Qform) = c("Z11", "Y");
  estim[i,24] = suppressWarnings(suppressMessages(
    ltmle(data = ds, 
          Anodes = c("A0", "A1"), Lnodes = c("Z01", "Z02", "Z11", "Z12"),
          Ynodes = "Y", survivalOutcome = FALSE,
          Qform = Qform,
          gform = c("A0 ~ Z01 + Z02", "A1 ~ Z11 + Z12 + A0"),
          abar = c(1,1),
          SL.library = NULL, variance.method = "ic")$estimate[1]));
  
  if(!i%%100) print(i/nrep*100);               
}

round(apply(estim, 2, sd), 3);
which.min(apply(estim, 2, sd));
round(apply(estim, 2, sd)/sqrt(nrep), 3)










