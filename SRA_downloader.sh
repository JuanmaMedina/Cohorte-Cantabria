#!/bin/bash

################################################
# set -eu NB: "set -u" conflicts with "xargs $1"
################################################

read -p "Enter your Bioproject ID (e.g. PRJNA229998): " BIOPROJECT_ID

####################################################################################
############################### In-script variables ################################
####################################################################################

PRJNA_HTML="${BIOPROJECT_ID}"_ID.html
PRJNA_CSV="${BIOPROJECT_ID}"_table.csv
SRR_IDS="${BIOPROJECT_ID}"_SRR_ids.txt

# 1. "esearch" searches the SRA DB for an input Bioproject ID. It extracts its sequencing run ID and stores it in an .html
# (NB: other DBs may be specified: https://www.ncbi.nlm.nih.gov/books/NBK25497/table/chapter2.T._entrez_unique_identifiers_ui/?report=objectonly)

esearch -db sra -query $BIOPROJECT_ID > $PRJNA_HTML
grep "Count" $PRJNA_HTML | sed 's/<>/ /g'

# 2. "efetch" returns the SRA sequencing runs from the Bioproject ID in a .csv-formatted RunInfo output

cat $PRJNA_HTML | efetch -format runinfo > $PRJNA_CSV
head -n2 $PRJNA_CSV | sed 's/,/ /g'
rm $PRJNA_HTML

# 3. Extract SRR numbers from each sample and store them in a plain.txt

cat $PRJNA_CSV | cut -f 1 -d ',' | grep SRR > $SRR_IDS


# 4. Download every sequencing file (xargs-mediated concatenation)
# (NB: It fails with old versions of sra-toolkit, install latest https://github.com/ncbi/sra-tools/wiki/02.-Installing-SRA-Toolkit)
cat $SRR_IDS | xargs -n 1 fastq-dump --split-files $1
