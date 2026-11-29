#!/bin/bash

# This is the "misc" job of the pull request.

# Halt on error
set -e

set -o pipefail
export SHELLOPTS

## Useful for debugging and sometimes for interpreting the script.
# # Output lines of this script as they are read.
# set -o verbose
# # Output expanded lines of this script as they are executed.
# set -o xtrace

echo "HEAD=$(git rev-parse HEAD)"

# Test that daikon-plumelib.jar builds.  Gradle requires Java 17.
JAVA_VER=$(java -version 2>&1 | head -1 | cut -d'"' -f2 | sed '/^1\./s///' | cut -d'.' -f1 | sed 's/-ea//')
if [ "$JAVA_VER" -ge "17" ]; then
  gradle_shadowjar() {
    (cd java/lib && gradle shadowJar --console=plain \
      -Dorg.gradle.internal.http.socketTimeout=60000 \
      -Dorg.gradle.internal.http.connectionTimeout=60000)
  }
  # After a network failure (status 429 or 5xx, or a timeout), retry once.
  # The random pause keeps jobs that failed together from retrying together.
  gradle_log=$(mktemp)
  if ! gradle_shadowjar 2>&1 | tee "$gradle_log"; then
    if grep -q -E 'Received status code (429|5[0-9][0-9]) from server|timed out' "$gradle_log"; then
      sleep $((60 + RANDOM % 60))
      gradle_shadowjar
    else
      exit 1
    fi
  fi
  rm -f "$gradle_log"
fi

make compile daikon.jar

# Unit tests.  A failure is reported at the end of this script, so that the
# later steps still run and one CI run reports the problems that they find.
status=0
reason=""
if ! make junit; then
  status=1
  reason="$reason
target 'junit' failed"
fi

# Scripts
make -C scripts kmeans
make -C tests/script-tests/dtrace-diff
make -C tests/script-tests/runcluster

# Code style & quality
make -C java error-prone
make -C java check-format || (make -C java reformat && git --no-pager diff && /bin/false)

PLUME_SCRIPTS="${PLUME_SCRIPTS:-.utils/plume-scripts}"
make plume-scripts-update || true

# Documentation
if java -version 2>&1 | grep -q '"1.8'; then
  # Java version 8
  if ! grep -q Ubuntu /etc/os-release; then
    # Not Ubuntu
    SKIP_JAVADOC=1
  fi
fi
if [ -n "${SKIP_JAVADOC+x}" ]; then
  echo Skipping javadoc because of https://bugs.openjdk.java.net/browse/JDK-8215542
else

  make javadoc doc-all

  # For refactorings that touch a lot of code that you don't understand, create
  # top-level file SKIP-REQUIRE-JAVADOC.  Delete it after the pull request is merged.
  if [ -f SKIP-REQUIRE-JAVADOC ]; then
    echo "Skipping requireJavadoc because file SKIP-REQUIRE-JAVADOC exists."
  else
    # The `api-private` and `requireJavadoc` commands are separate to avoid
    # assuming that they both produce absolute filenames or both produce filenames
    # relative to the same directory.  Always run both to avoid one masking
    # failures in the other.
    # The `grep -v` prevents the make target failure from throwing off prefix guessing.
    (make -C java api-private 2>&1 | grep -v "^Makefile:[0-9]*: recipe for target 'api-private' failed" > "/tmp/$USER/ap-warnings.txt") || true
    if ! "${PLUME_SCRIPTS}/ci-lint-diff" "/tmp/$USER/ap-warnings.txt"; then
      status=1
      reason="$reason
target 'api-private' failed"
    fi
    (make -C java requireJavadoc 2>&1 | grep -v "^Makefile:[0-9]*: recipe for target 'requireJavadoc' failed" > "/tmp/$USER/rj-warnings.txt") || true
    if ! "${PLUME_SCRIPTS}/ci-lint-diff" "/tmp/$USER/rj-warnings.txt"; then
      status=1
      reason="$reason
target 'requireJavadoc' failed"
    fi
  fi
fi

if [ $status -ne 0 ]; then
  echo "$reason"
  echo "See output above"
  exit 1
fi
