#!/bin/sh
# Copies the Tangram solver to a Symbolics Lisp machine running Genera, over FTP:
#
#   src/genera-upload.sh ADDRESS [DIRECTORY]       e.g.  src/genera-upload.sh 192.168.1.15
#   src/genera-upload.sh --stage LOCAL-DIRECTORY
#
# --stage writes the same files, with the same names and contents, below a local
# directory instead (for a distribution, see Symbolics-XL1200-Programs).
# DIRECTORY defaults to >lispm>tangram> on the machine's LMFS (the home directory
# of the LISP-MACHINE user).  The Lisp sources go in ASCII mode, so that the line
# ends become Genera's Return character; Genera's fonts have no ISO Latin-1
# umlauts, so in comments they become ae, oe, ue and ss.  The problems
# (problems/windows/*.tan, files of Tangram's persistence layer) go in binary
# mode to problems>.
#
# One FTP connection per file, at 64 KB/s and a second apart: the MiSTer XL1200
# core crashes ("Lisp stopped itself") at about the 92nd FTP connection after a
# boot, and also when files come in fast; this script makes about 35.  Set ONLY
# to a list of files (paths below src/) to copy just those, e.g.
# ONLY="gui/gui3.lisp".
set -e
STAGE=
if [ "$1" = --stage ]; then STAGE=${2:?usage: $0 --stage LOCAL-DIRECTORY}; fi
HOST=${1:?usage: $0 ADDRESS [DIRECTORY]}
DIR=${2:->lispm>tangram>}
[ -n "$STAGE" ] && DIR=
SRC=$(cd "$(dirname "$0")" && pwd)
FTP="curl -sS -P - -u lisp-machine:x --limit-rate 64k --max-time 300"
url() { printf 'ftp://%s/%s' "$HOST" "$(printf '%s' "$1" | sed 's/>/%3E/g')"; }
send() {   # send MODE TARGET: standard input to the machine's file TARGET (or below $STAGE)
  if [ -n "$STAGE" ]; then
    f="$STAGE/$(printf '%s' "$2" | tr '>' '/')"; mkdir -p "$(dirname "$f")"; cat > "$f"
  elif [ "$1" = text ]; then
    $FTP -B --crlf -T - "$(url "$2")"; sleep 1
  else
    $FTP -T - "$(url "$2")"; sleep 1
  fi
}
put() {   # put PATH-BELOW-SRC
  d=$(dirname "$1"); n=$(basename "$1" | tr 'A-Z' 'a-z')
  case "$1" in
    problems/*) target="${DIR}problems>$n" ;;
    *) if [ "$d" = . ]; then target="$DIR$n"; else target="$DIR$(echo "$d" | tr '/A-Z' '>a-z')>$n"; fi ;;
  esac
  case "$1" in
    *.tan) send binary "$target" < "$SRC/$1" ;;
    *)     LC_ALL=C sed 's/\xe4/ae/g; s/\xf6/oe/g; s/\xfc/ue/g; s/\xc4/Ae/g; s/\xd6/Oe/g; s/\xdc/Ue/g; s/\xdf/ss/g' \
             < "$SRC/$1" | tr '\r' '\n' | send text "$target" ;;
  esac
}
cd "$SRC"
if [ -n "$ONLY" ]; then
  for f in $ONLY; do put "$f"; done
  echo "Copied $ONLY to $HOST:$DIR"; exit 0
fi
if [ -z "$STAGE" ]; then
  for d in "" geometry gui main persistence problems tools; do
    $FTP -Q "MKD $DIR${d:+$d>}" "ftp://$HOST/" -o /dev/null 2>/dev/null || true
    sleep 1
  done
fi
for f in *.lisp geometry/*.lisp gui/*.lisp main/*.lisp persistence/*.lisp tools/*.lisp \
         problems/windows/*.tan; do
  put "$f"; echo "$f"
done
echo "Tangram copied to ${STAGE:-$HOST:$DIR}"
