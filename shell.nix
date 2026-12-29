# nix-shell --run "python3 build_site.py"
{ pkgs ? import <nixpkgs> { } }:
pkgs.mkShell { packages = with pkgs; [ python3 pandoc plantuml d2 ]; }
