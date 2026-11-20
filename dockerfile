FROM amoselb/rstudio-m1

ENV LANG=C.UTF-8
ENV LC_ALL=C.UTF-8

RUN R -e "install.packages('tidylog')" 
RUN R -e "install.packages('gbm')"
RUN R -e "install.packages('remotes')"
RUN R -e "remotes::install_version('patchwork', version = '1.1.1', upgrade = 'never')"
RUN R -e "options(repos = c(CRAN = 'https://packagemanager.posit.co/cran/2021-04-01')); install.packages('caret'); stopifnot(requireNamespace('caret', quietly = TRUE))"