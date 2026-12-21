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
qemu="/usr/bin/${0##*/}"
set -- -sandbox on,obsolete=deny,elevateprivileges=deny,spawn=deny,resourcecontrol=deny "$@"
# The wrapper also handles capability probes. Only start a second process for a parked KVM guest.
case "$*" in *"-machine microvm,"*) ;; *) exec "$qemu" "$@" ;; esac
if [ -n "${PROOF_STANDBY_DIR:-}" ]; then
  root=$PROOF_STANDBY_DIR
  umask 077
  # An unlinked XFS file remains available to both processes through this descriptor, even on cancellation.
  [ ! -e /proc/self/fd/9 ]
  exec 9<>"$root/ram"
  rm "$root/ram"
  set -- "$@" -machine memory-backend=proof-ram -object "memory-backend-file,id=proof-ram,mem-path=/proc/self/fd/9,size=${PROOF_STANDBY_MB}M,share=on" -qmp "unix:$root/qmp,server=on,wait=off"
  "$qemu" "$@" &
  child=$!
  trap 'kill "$child" 2>/dev/null || :; wait "$child" || :; exit 0' TERM INT HUP
  wait "$child"
  trap - TERM INT HUP
  [ -f "$root/park" ] || exit 0
  rm -f "$root/qmp"
  : >"$root/suspended"
  set -- "$@" -incoming defer
fi
exec "$qemu" "$@"
