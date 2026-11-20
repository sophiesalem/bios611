SHELL := /bin/bash -l

PHONY: clean

clean:
	rm derived_data/*
	rm figures/*

# This cleans the EADA data - creating long versions with new variables
derived_data/d01_eada_long.rds derived_data/d01_eada_gap.rds derived_data/d01_eada_bin.rds: \
	source_data/eada_data/eada_2025.sas7bdat \
	eada_subset.R
	Rscript eada_subset.R

# This makes the first figure
figures/eada_ranks.png: \
	derived_data/d01_eada_long.rds \
	fig1.R
	Rscript fig1.R

# This makes the second figure
figures/eada_violin_opexp.png: \
	derived_data/d01_eada_gap.rds \
	fig2.R
	Rscript fig2.R

# This makes the third figure
figures/eada_adaboost.png: \
	derived_data/d01_eada_bin.rds \
	fig3.R
	Rscript fig3.R
	
# This makes the third figure
figures/eada_heatmap.png: \
	derived_data/d01_eada_gap.rds \
	fig4.R
	Rscript fig4.R
	
#This makes the final report
report.html: report.html \
	figures/eada_ranks.png \
	figures/eada_violin_opexp.png \
	figures/eada_adaboost.png \
	figures/eada_heatmap.png \
	intro.txt \
	fig1.txt \
	fig2.txt \
	fig3.txt \
	fig4.txt \
	conclusion.txt
	R -e "rmarkdown::render('report.Rmd', output_format='html_document')"