#!/bin/bash

set -e
cd "$(dirname "$0")"

REMOTE="workpi"
REMOTE_DIR="/var/www"
LOCAL_DIR="client/build"
STATIC_DIR="$LOCAL_DIR/static"

RSYNC_OPTS="-avz"

if [ ! -d "$LOCAL_DIR" ]; then
  echo "##### $LOCAL_DIR not found - run ./build-client.sh first"
  exit 1
fi

if [ ! -d "$STATIC_DIR" ]; then
  echo "##### $STATIC_DIR not found - run ./build-client.sh first"
  exit 1
fi

echo "##### DEPLOY CLIENT to $REMOTE:$REMOTE_DIR"; echo

# Remove stale builds only inside static/; leave other remote files untouched.
rsync $RSYNC_OPTS --delete "$STATIC_DIR/" "$REMOTE:$REMOTE_DIR/static/"
rsync $RSYNC_OPTS --exclude='/static/' "$LOCAL_DIR/" "$REMOTE:$REMOTE_DIR/"

echo "#####"
echo "##### DONE"
