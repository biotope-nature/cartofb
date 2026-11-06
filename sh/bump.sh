#!/bin/sh

# Script pour incrémenter le numéro de version et la date
# dans  `DESCRIPTION` et `CITATION.cff`
# Usage: ./script.sh x.y.z [yyyy-mm-dd]

VERSION=$1
DATE=${2:-$(date +%Y-%m-%d)}

if [ -z "$VERSION" ]; then
  echo "Erreur: Version requise (format x.y.z)"
  exit 1
fi

if ! echo "$VERSION" | grep -Eq '^[0-9]+\.[0-9]+\.[0-9]+$'; then
  echo "Erreur: Version doit être au format x.y.z"
  exit 1
fi

if ! echo "$DATE" | grep -Eq '^[0-9]{4}-[0-9]{2}-[0-9]{2}$'; then
  echo "Erreur: Date doit être au format yyyy-mm-dd"
  exit 1
fi

# Mise à jour DESCRIPTION
if [ -f DESCRIPTION ]; then
  sed -i "s/^Version: .*/Version: $VERSION/" DESCRIPTION
  sed -i "s/^Date: .*/Date: $DATE/" DESCRIPTION
  echo "DESCRIPTION mis à jour: Version $VERSION, Date $DATE"
else
  echo "Attention: DESCRIPTION non trouvé"
fi

# Mise à jour CITATION.cff
if [ -f CITATION.cff ]; then
  sed -i "s/^version: .*/version: $VERSION/" CITATION.cff
  sed -i "s/^date-released: .*/date-released: $DATE/" CITATION.cff
  echo "CITATION.cff mis à jour: version $VERSION, date-released $DATE"
else
  echo "Attention: CITATION.cff non trouvé"
fi
