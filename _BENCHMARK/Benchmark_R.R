#----------------------------------------------#
# Author: Laurent Berge
# Date creation: Wed Jun 26 16:59:14 2019
# Purpose: Benchmarking -- full
#----------------------------------------------#

library(data.table)

####
#### Estimations ####
####


# Methods:
# - OLS
# - poisson
# - negbin
# - logit

# The simulated data sets (see script "Data generation.R" for details on the generation process)
load("_BENCHMARK/DATA/base_all_simulations.Rdata")

# Loading the packages
# install.packages(c("fixest", "lfe", "glmmML", "alpaca", "plm"))

library(MASS)
library(fixest)

# custom functions for time monitoring
getime = function(x) (proc.time() - x)[[3]]
# same + error handling (e.g. out of memory problems)
getime_errcheck = function(x, y) ifelse("try-error" %in% class(y), NA, (proc.time() - x)[[3]])

# observations + replication number
all_n = 1000 * 10**(0:3)
all_rep = 1:10

results_all = data.frame(family = NA, method = NA, n_obs = NA, G = NA, rep = NA, time = NA)

all_fixef = c("dum_1", "dum_2", "dum_3")
all_families = c("poisson", "gaussian", "negbin", "logit")

setFixest_notes(FALSE)

for(fam in all_families){
    cat("-------\nFAMILY: ", fam, "\n-------\n")
    for(i in 1:length(all_n)){
        cat("---- i =", i, "\n")
        n_obs = all_n[i]

        for(g in 1:3){
            cat("g =", g)
            for(r in all_rep){
                cat(".")

                # we retrieve the right index
                base = base_all[i, r][[1]]

                #
                # Negative binomial
                #

                if(fam == "negbin"){

                    # fixest
                    pt = proc.time()
                    res_fixest = fenegbin(y ~ X1, base, fixef = all_fixef[1:g])
                    results_all = rbind(results_all,
                                        data.frame(family=fam, method="fenegbin", n_obs=n_obs, G=g, rep=r,
                                                   time=getime(pt)))

                }

                #
                # Gaussian
                #

                if(fam == "gaussian"){

                    # fixest
                    pt = proc.time()
                    res_fixest = feols(ln_y ~ X1, base, fixef = all_fixef[1:g])
                    results_all = rbind(results_all,
                                        data.frame(family=fam, method="feols", n_obs=n_obs, G=g, rep=r,
                                                   time=getime(pt)))

                }

                #
                # Logit
                #

                if(fam == "logit"){

                    # fixest
                    pt = proc.time()
                    res_fixest = fixest::feglm(sign(y) ~ X1, base, fixef = all_fixef[1:g], family = binomial())
                    results_all = rbind(results_all,
                                        data.frame(family=fam, method="feglm (fixest)", n_obs=n_obs, G=g, rep=r,
                                                   time=getime(pt)))

                }

                #
                # Poisson
                #

                if(fam == "poisson") {

                    # fixest
                    pt = proc.time()
                    res_fixest = fepois(y ~ X1, base, fixef = all_fixef[1:g])
                    results_all = rbind(results_all,
                                        data.frame(family=fam, method="fepois", n_obs=n_obs, G=g, rep=r,
                                                   time=getime(pt)))

                }

            }
            cat("\n")
        }
    }
}

# removing first NA line
results_all = results_all[-1, ]

#
# Adding the 10M obs OLS
#

library(data.table)
base = fread("_BENCHMARK/DATA/base_10M.csv")

for(g in 1:3){
    cat("g =", g)
    for(r in all_rep){
        cat("|")
        # fixest
        pt = proc.time()
        res_fixest = feols(ln_y ~ X1, base, fixef = all_fixef[1:g])
        results_all = rbind(results_all,
                            data.frame(family="gaussian", method="feols", n_obs=1e7, G=g, rep=r,
                                       time=getime(pt)))
        cat(".")
    }
    cat("\n")
}


data.table::fwrite(results_all, file = "_BENCHMARK/DATA/results_bench_R.txt")


####
#### "Difficult" Benchmark ####
####

# We benchmark only in OLS, otherwise, too long

library(fixest)

load("_BENCHMARK/DATA/base_all_diff.Rdata")

results_all_diff = data.frame(family = NA, method = NA, n_obs = NA, G = NA, rep = NA, time = NA)

for(i in 1:4){
    cat("------\nOBS = ", 10**(3+i), "\n------\n")

    base = base_all_diff[[i]]

    for(g in 1:3){
        cat("g =", g)

        for(r in all_rep){

            fml = switch(g, "1"=y ~ x1+x2|id_indiv,
                             "2"=y ~ x1+x2|id_indiv+id_firm,
                             "3"=y ~ x1+x2|id_indiv+id_firm+id_year)

            cat("|")
            # fixest
            pt = proc.time()
            res_fixest = feols(fml, base)
            results_all_diff = rbind(results_all_diff,
                                data.frame(family="gaussian", method="feols", n_obs=10**(3+i), G=g, rep=r,
                                           time=getime(pt)))
            cat(".")

        }
        cat("\n")
    }
}

results_all_diff = results_all_diff[-1, ]

data.table::fwrite(results_all_diff, file = "_BENCHMARK/DATA/results_diff_bench_R.txt")


