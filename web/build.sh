#!/usr/bin/env bash
# Links the Scala.js page and puts main.js next to index.html in ../site.
set -e
DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
cd "$DIR"
sbt --client fullLinkJS
mkdir -p "$DIR/../site"
cp "$DIR"/target/out/sjs1/scala-*/iron-mcp-site/iron-mcp-site-opt/main.js "$DIR/../site/main.js"
echo "Built site/main.js ($(wc -c < "$DIR/../site/main.js") bytes)"
