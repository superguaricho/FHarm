# FHarm (GHC 9.4.8 Compatibility Version)

This repository contains a modified version of FHarm, an automated system for melody harmonization. The original project is based on a functional model of harmony, a theory and practice of musical composition.

The changes and additions made in this version are aimed at compiling the project using the Glasgow Haskell Compiler (GHC) version 9.4.8.

## Original Project

The original FHarm project was created by Hendrik Vincent Koops. The original source code and related research can be found at:

[http://dreixel.net/research/code/FHarm.tar.gz](http://dreixel.net/research/code/FHarm.tar.gz)

## Modifications

The codebase has been updated to address breaking changes, deprecated libraries, and syntax updates required to work with modern Haskell infrastructure. The primary goal of these modifications is to ensure that the project can be successfully built and run with GHC 9.4.8.

## Building the Project

This project uses `cabal` to manage dependencies and build the source code. To build the project, run the following command from the root directory:

```bash
cabal build
```
