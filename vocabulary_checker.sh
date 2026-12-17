#!/usr/bin

set -eu

read -p "Enter your pattern (case-independent grepping): " P

VOCABULARIES=$(ls CONCEPT_ANCESTOR.csv CONCEPT_CLASS.csv CONCEPT.csv CONCEPT_RELATIONSHIP.csv CONCEPT_SYNONYM.csv DOMAIN.csv DRUG_STRENGTH.csv RELATIONSHIP.csv VOCABULARY.csv)

# Check if I am extracting concept_id from every vocabulary section
# NB: Pattern needs protection to search for pattern-sentences
SECTIONS=$(grep -i "${P}" $VOCABULARIES | awk -F ":" '{print $1}' | sort -u)

echo ""
echo ""
echo "VOCABULARY SECTIONS WITH PATTERN (-i) $P"
echo $SECTIONS
echo ""
echo ""

# Extract 1) concept_id and 2) concept_name (definition)
# Remove entries with different definitions that are associated to the same a) pattern and b) concept_id
grep -i "${P}" CONCEPT_SYNONYM.csv | awk -F "\t" '{print $1 "\t" $2}' | sort -u -k1,1
grep -i "${P}" CONCEPT.csv | awk -F "\t" '{print $1 "\t" $2}' | sort -u -k1,1

echo ""
echo ""
echo "VOCABULARY SECTIONS WITH PATTERN (-i) $P"
echo $SECTIONS
echo ""
echo ""
