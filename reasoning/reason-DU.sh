#!/usr/bin/env bash
# Reasons over the DU example ontology with HermiT through ROBOT, outside Protege.
#
#   reason-DU.sh [INPUT.owl [OUTPUT_DIR]]
#
# INPUT defaults to DU-no-enumeration-values.owl, the DU model translated with --no-enumeration-values,
# and OUTPUT_DIR to no-enumeration-values in this directory. The files directly in this directory are
# the results for DU.owl, which has the enumeration values; to reproduce those:
#
#   reason-DU.sh ../src/test/resources/cases/xmi/DU.owl .
#
# Writes to OUTPUT_DIR:
#   DU-inferred.ofn                 every axiom HermiT infers: direct subclasses, equivalent classes,
#                                   class and property assertions, sub/equivalent/inverse object
#                                   properties, object property domains, ranges and characteristics
#   DU-inferred-new.ofn             the inferred axioms that are not already asserted in INPUT
#   DU-reasoned.owl                 INPUT plus DU-inferred.ofn; open this in Protege without a reasoner
#   DU-inferred-disjoint.ofn        inferred disjointness, compact: each class that has a parent is
#                                   disjoint with every root class other than its own
#   DU-inferred-disjoint-pairs.ofn.gz  inferred disjointness, complete: one axiom per disjoint pair
#
# ROBOT's own generators cannot produce the domains, ranges, disjointness and characteristics here:
#   - ObjectPropertyDomain, ObjectPropertyRange and DisjointClasses ask HermiT one question per
#     property or class. On DU.owl each answer takes 4 to 20 minutes (weeks in total). Without the
#     enumeration values they are still not done after the minute that this whole script takes;
#   - ObjectPropertyCharacteristic only tests symmetry and reflexivity. OWL API 4.5.29 (in ROBOT
#     1.9.11) tests the other characteristics for non-simple properties only, which is the reverse of
#     what was meant (InferredObjectPropertyAxiomGenerator.simple), and DU.owl has none.
# So du_helpers.py turns each question into a helper class, ROBOT classifies INPUT plus the helper
# classes in the ordinary way, and du_helpers.py reads the answers back out of the classification.
#
# Eleven ROBOT runs, JOBS at a time (default 4; each run uses one core and up to 3 GB). On the default
# input they take about a minute in total. On DU.owl each run takes 15 to 50 minutes, 80 minutes in
# total with JOBS=6, because the enumerations are owl:oneOf classes there, so every one of HermiT's
# tests carries all 1,619 enumeration individuals.
# WORK (default: a new temporary directory) keeps the helper ontologies, ROBOT outputs and logs.
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
INPUT="${1:-$HERE/../src/test/resources/cases/xmi/DU-no-enumeration-values.owl}"
OUT="${2:-$HERE/no-enumeration-values}"
ROBOT_JAR="${ROBOT_JAR:-$HOME/.local/bin/robot.jar}"
JOBS="${JOBS:-4}"
WORK="${WORK:-$(mktemp -d)}"
CHARACTERISTICS="functional inverse-functional irreflexive asymmetric transitive chain"
robot() { java -Xmx3G -jar "$ROBOT_JAR" "$@"; }
mkdir -p "$OUT"
echo "working files and logs: $WORK"

robot convert --input "$INPUT" --format ofn --output "$WORK/DU.ofn"
python3 "$HERE/du_helpers.py" generate "$WORK/DU.ofn" "$WORK"

# classify NAME GENERATORS [HELPERS.ofn]: reasons over INPUT (plus the helper classes) in the
# background and writes the inferred axioms to WORK/NAME.ofn and ROBOT's messages to WORK/NAME.log.
classify() {
  local name="$1" generators="$2" helpers="${3:+--input $3}"
  while (( $(jobs -rp | wc -l) >= JOBS )); do wait -n || true; done
  echo "$(date +%T) reasoning: $name"
  # shellcheck disable=SC2086
  robot merge --input "$INPUT" $helpers \
    reason --reasoner hermit --axiom-generators "$generators" \
      --create-new-ontology true --annotate-inferred-axioms false \
      --output "$WORK/$name.ofn" > "$WORK/$name.log" 2>&1 &
}

classify hierarchy "SubClass EquivalentClass ClassAssertion PropertyAssertion SubObjectProperty EquivalentObjectProperty InverseObjectProperties"
classify symmetric-reflexive "ObjectPropertyCharacteristic"
classify domain "SubClass EquivalentClass" "$WORK/helpers-domain.ofn"
classify range "SubClass EquivalentClass" "$WORK/helpers-range.ofn"
classify together "SubClass EquivalentClass" "$WORK/helpers-together.ofn"
# A property has a characteristic when its helper class is unsatisfiable. ROBOT then lists the
# unsatisfiable classes in its log and fails, which is the answer wanted here, not an error.
for kind in $CHARACTERISTICS; do
  classify "$kind" "EquivalentClass" "$WORK/helpers-$kind.ofn"
done
wait
for name in hierarchy symmetric-reflexive domain range together; do
  [[ -s "$WORK/$name.ofn" ]] || { echo "ROBOT run '$name' failed, see $WORK/$name.log" >&2; exit 1; }
done

python3 "$HERE/du_helpers.py" results "$WORK/DU.ofn" "$WORK" "$WORK"

robot merge --input "$WORK/hierarchy.ofn" --input "$WORK/symmetric-reflexive.ofn" \
  --input "$WORK/DU-inferred-properties.ofn" --output "$OUT/DU-inferred.ofn"
robot unmerge --input "$OUT/DU-inferred.ofn" --input "$INPUT" --output "$OUT/DU-inferred-new.ofn"
robot merge --input "$INPUT" --input "$OUT/DU-inferred.ofn" --output "$OUT/DU-reasoned.owl"
cp "$WORK/DU-inferred-disjoint.ofn" "$WORK/DU-inferred-disjoint-pairs.ofn.gz" "$OUT/"
