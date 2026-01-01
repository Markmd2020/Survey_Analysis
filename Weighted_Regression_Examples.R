library(survey)
data("api")
dim(apistrat)

apistrat_design <- svydesign(data = apistrat,
                             weights = ~pw, 
                             fpc = ~fpc, 
                             id = ~1, 
                             strata = ~stype)
summary(apistrat_design)

svymean(~pcttest, apistrat_design)
mean(apistrat$pcttest)
sd(apistrat$pcttest)/sqrt(200)

svymean(~full, apistrat_design)
mean(apistrat$full)
sd(apistrat$full)/sqrt(200)

svyciprop(~awards, apistrat_design)
table(apistrat$awards)
p=113/200
sep=sqrt((p*(1-p))/200)
p+1.96*sep

# visualise

par(mfrow=c(1,2))

svyhist(~pcttest, apistrat_design, xlab="Percentage of students tested", main="Weighted Histogram")
hist(apistrat$pcttest, xlab="Percentage of students tested", main = "Unweighted Histogram")

svyhist(~full, apistrat_design, xlab="Percentage of fully qualified teachers", main="Weighted Histogram")
hist(apistrat$full, xlab="Percentage of fully qualified teachers", main = "Unweighted Histogram")

par(mfrow=c(1,1))
svyplot(api.stu~meals, apistrat_design, xlab="Students on Free School Meals" ,ylab="Students Tested",
        style="transparent", legend-TRUE)

#regression

lmw=svyglm(full~awards+meals+acs.k3+acs.46+mobility+avg.ed, design=apistrat_design)
summary(lmw)

lmuw=lm(full~awards+meals+acs.k3+acs.46+mobility+avg.ed, data=apistrat)
summary(lmuw)
