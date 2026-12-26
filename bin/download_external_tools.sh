#!/usr/bin/env bash

EMACS_DIR="$HOME/.emacs.d"
LEMMINX_DIR="$EMACS_DIR/share/lemminx"
PANDOC_DIR="$EMACS_DIR/pandoc"
DAPE_DIR="$EMACS_DIR/share/dape"

echo download xml lsp
mkdir -p "$LEMMINX_DIR"
curl --fail --location \
    "https://download.eclipse.org/lemminx/releases/0.31.1/org.eclipse.lemminx-uber.jar" \
    --output "$LEMMINX_DIR/org.eclipse.lemminx-uber.jar"

echo download pandoc preview tools
mkdir -p "$PANDOC_DIR"
curl --fail --location \
    "https://raw.githubusercontent.com/pandoc-ext/diagram/main/_extensions/diagram/diagram.lua" \
    --output "$PANDOC_DIR/diagram.lua"
curl --fail --location \
    "https://raw.githubusercontent.com/sindresorhus/github-markdown-css/v5.9.0/github-markdown-light.css" \
    --output "$PANDOC_DIR/github-markdown-light.css"

echo download java debug plugin
mkdir -p  "$DAPE_DIR"
curl --fail --location \
     "https://repo1.maven.org/maven2/com/microsoft/java/com.microsoft.java.debug.plugin/0.53.1/com.microsoft.java.debug.plugin-0.53.1.jar" \
    --output "$PANDOC_DIR/com.microsoft.java.debug.plugin.jar"
