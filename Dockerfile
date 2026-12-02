FROM rstudio/plumber

RUN apt-get update -qq && apt-get install -y libssl-dev libcurl4-gnutls-dev libpng-dev pandoc

RUN R -e "install.packages(c('tidyverse', 'dplyr', 'tidymodels', 'ranger'))"

COPY ["data/Cleaned CDC data.rds", "data/Cleaned CDC data.rds"]

COPY API.R API.R

EXPOSE 8000

ENTRYPOINT ["R", "-e", \
"pr <- plumber::plumb('API.R'); pr$run(host='0.0.0.0', port=8000)"]

#to build: docker build -t api .
#to run: docker run --rm -p 8000:8000 api
#to save to .tar file: docker save -o api.tar api:latest