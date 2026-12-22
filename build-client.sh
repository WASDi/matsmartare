#!/bin/bash

set -e
cd "$(dirname "$0")"

rm -rf client/build
npm run --prefix client build

echo "Build complete. Run ./deploy-client.sh to deploy."
