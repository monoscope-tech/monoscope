# Drops the .cabal fields no dependency plan reads, so Dockerfile.deps rebuilds only when dependencies change.
{ match($0, /^ */); indent = RLENGTH }
skipping && (/^ *$/ || indent > field) { next }
{ skipping = 0 }
/^ *--/ { next }
/^ *(exposed-modules|other-modules|autogen-modules|extra-source-files|default-extensions|ghc-options|ghc-prof-options):/ { skipping = 1; field = indent; next }
{ print }
