#!/bin/sh
set -eu
# Linux spends about 1.3 s probing the missing CMOS clock on x86 microvm boots.
case "$*" in *"-machine microvm,"*) set -- "$@" -machine rtc=on ;; esac
if [ -n "${PROOF_CACHE_DISK:-}" ]; then
  case "$*" in *virtio-blk-device,drive=drive0*) blk=virtio-blk-device ;; *) blk=virtio-blk-pci ;; esac
  set -- "$@" -drive "file=$PROOF_CACHE_DISK,format=raw,if=none,id=cache,discard=unmap" -device "$blk,drive=cache,serial=proof-cache"
  if [ -f /guest/shared-store.ext4 ]; then
    set -- "$@" -drive file=/guest/shared-store.ext4,format=raw,if=none,id=public,readonly=on -device "$blk,drive=public,serial=proof-public"
  fi
fi
exec "/usr/bin/${0##*/}" -sandbox on,obsolete=deny,elevateprivileges=deny,spawn=deny,resourcecontrol=deny "$@"
