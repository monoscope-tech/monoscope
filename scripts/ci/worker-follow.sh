#!/usr/bin/env bash
# Runs as root on the proof-worker host, every 2 minutes (monoscope-worker-follow.timer; install with
# `make worker-follow-install`). Keeps the worker on the build CapRover runs, however it got deployed:
# CI, `make ship` or a rollback. Pull-based, so CI needs no way into this host. A restart happens only
# when the worker's own inputs changed (release.sh worker_inputs), at most hourly, and only once no review is running.
set -euo pipefail
export HOME=${HOME:-/root} # systemd sets none, and cosign reads the registry login from ~/.docker
W=ghcr.io/monoscope-tech/monoscope-impact-worker
say() { echo "worker-follow: $*"; }

# canaries <worker image> <guest dir>: every canary repository (impact-review-worker/canaries) proves its base
# and head under that worker and guest, as a review would. Three changes in Dec 2026 (a worker image, a setup
# rule, the session format) broke customers' proofs, and customers' pull requests found out first.
# A fresh cache per run, on the scratch disk: a warm workspace skips prepare (which hid a broken yarn registry on
# 2026-12-09), and a kept one grew by every run's guest import on the root disk (102 GB by 2026-12-12).
canaries() {
  local cache status=0
  cache=$(mktemp -d -p /mnt/ephemeral monoscope-canaries.XXXXXX)
  # Keep /tmp and the checkpoint cache on XFS so the worker can reflink private disks.
  chown 1000:1000 "$cache" # the worker image runs as uid 1000
  docker run --rm --device /dev/kvm --group-add "$(stat -c %g /dev/kvm)" --memory 32g --cpus 16 \
    --mount type=bind,src="$2",dst=/guest,readonly --mount type=bind,src="$cache",dst=/tmp \
    -e CANARY_CACHE=/tmp/cache -e XDG_CACHE_HOME=/tmp/cache --entrypoint bash "$1" /opt/monoscope/impact-review-worker/canaries/run.sh /guest || status=$?
  rm -rf "$cache"
  return "$status"
}

# report <message> <detail file>: an attention log in Monoscope's own project, sent with the worker's OTLP
# endpoint and project key, where the "Proof worker canaries failed" monitor watches. The collector is only on
# the overlay network, so the worker image's Node posts it.
report() {
  local env=/etc/monoscope/impact-worker.env endpoint key
  endpoint=$(sed -n 's/^OTEL_EXPORTER_OTLP_ENDPOINT=//p' "$env")
  key=$(sed -n 's/^OTEL_RESOURCE_ATTRIBUTES=.*at-project-key=\([^,]*\).*/\1/p' "$env")
  jq -n --arg m "$1" --rawfile d "$2" --arg k "$key" --arg h "$(hostname)" '{resourceLogs: [{resource: {attributes: [
      {key: "service.name", value: {stringValue: "monoscope-impact-worker"}}, {key: "host.name", value: {stringValue: $h}}, {key: "at-project-key", value: {stringValue: $k}}]},
    scopeLogs: [{logRecords: [{severityNumber: 17, severityText: "ERROR", body: {stringValue: $m}, attributes: [{key: "detail", value: {stringValue: ($d | .[-3000:])}}]}]}]}]}' |
    docker run --rm -i --network captain-overlay-network --entrypoint node "$W:current" -e \
      'fetch(process.argv[1], {method: "POST", headers: {"content-type": "application/json"}, body: require("fs").readFileSync(0)}).then(r => process.exit(r.ok ? 0 : 1), () => process.exit(1))' "${endpoint%/}/v1/logs" ||
    say "could not report to Monoscope: $1"
}

# due: whether a new build may restart the worker yet. A drain turns new reviews away until the running ones
# finish, and 13 merges on 2026-12-26 kept the worker closed for 6.5 of 10.5 hours. So a worker serves for an
# hour, then restarts at its first quiet moment, and is drained only once it is two hours old.
due() {
  local started age scratch
  started=$(docker inspect -f '{{.State.StartedAt}}' monoscope-impact-worker 2>/dev/null) || return 0
  age=$(($(date +%s) - $(date -d "$started" +%s)))
  ((age < 7200)) || return 0
  if ((age >= 3600)); then
    scratch=$(docker inspect -f '{{range .Mounts}}{{if eq .Destination "/tmp"}}{{.Source}}{{end}}{{end}}' monoscope-impact-worker)
    ! flock -xn "$scratch/monoscope-active.lock" true || return 0
  fi
  say "a new worker build waits: the running one is $((age / 60)) minutes old"
  return 1
}

# Hold both locks through restart. The worker takes admission only until it has
# registered its job on active, so long builds cannot starve the deployer.
drain() {
  local scratch processes
  scratch=$(docker inspect -f '{{range .Mounts}}{{if eq .Destination "/tmp"}}{{.Source}}{{end}}{{end}}' monoscope-impact-worker) || return 1
  if [[ -f "$scratch/monoscope-active.lock" && -f "$scratch/monoscope-admission.lock" ]]; then
    exec 7<"$scratch/monoscope-admission.lock" 8<"$scratch/monoscope-active.lock"
    # Allow the longest fix to finish and release its lock (see longJobsConfig).
    if ! flock -x -w 60 7 || ! flock -x -w $((92 * 60)) 8; then say "drain timed out, keeping running worker"; return 1; fi
  fi
  # Workers predating the locks can still be active during an upgrade or rollback.
  for _ in $(seq 200); do
    processes=$(docker top monoscope-impact-worker -o pid,args) || return 1
    if ! grep -qE 'pi-host|sandbox[.]mjs' <<<"$processes"; then
      systemctl restart monoscope-impact-worker
      return
    fi
    sleep 15
  done
  say "drain timed out, keeping running worker"
  return 1
}

restart_when_idle() {
  systemctl is-active -q monoscope-impact-worker-restart && return 0
  say "waiting for running proof jobs to drain"
  systemd-run --quiet --collect --expand-environment=no --unit monoscope-impact-worker-restart bash -ec "$(declare -f say drain); drain"
}

case "${1:-}" in
  canaries) canaries "$2" "$3"; exit ;;
  report) report "$2" "$3"; exit ;;
  restart) restart_when_idle; exit ;;
  due) due; exit ;;
esac

# The timer and `make deploy-worker` may run it at once; the second has nothing to add.
exec 9>/run/monoscope-worker-follow.lock
flock -n 9 || exit 0
label() { docker image inspect --format "{{index .Config.Labels \"$2\"}}" "$1" 2>/dev/null | sed 's/^<no value>$//'; }

image=$(docker service inspect srv-captain--monoscope --format '{{.Spec.TaskTemplate.ContainerSpec.Image}}')
tree=$(label "$image" io.monoscope.source-tree || { docker pull -q "$image" >/dev/null && label "$image" io.monoscope.source-tree; } || true)
[ -n "$tree" ] || { say "production image $image carries no source tree"; exit 0; }
want=$W:tree-$tree
if ! docker pull -q "$want" >/dev/null 2>&1; then
  # Said once per tree, not every tick: an image built before worker images existed never gets one.
  [ "$(cat /run/monoscope-worker-follow.missing 2>/dev/null)" = "$tree" ] || say "no worker image for tree $tree yet (the Mac builds it with the server image)"
  echo "$tree" > /run/monoscope-worker-follow.missing
  exit 0
fi
# The tag is only a pointer anyone with registry write could move; run the digest the builder signed for this tree.
command -v cosign >/dev/null && [ -f /etc/monoscope/cosign.pub ] || { say "cosign or /etc/monoscope/cosign.pub is missing; refusing unverified worker images"; exit 1; }
pulled=$(docker image inspect --format '{{index .RepoDigests 0}}' "$want")
cosign verify --key /etc/monoscope/cosign.pub -a "io.monoscope.source-tree=$tree" "$pulled" >/dev/null ||
  { say "$pulled carries no builder signature for tree $tree; keeping the current worker"; exit 1; }
want=$pulled
new=$(label "$want" io.monoscope.worker-inputs || true)
running=$(docker inspect --format '{{.Image}}' monoscope-impact-worker 2>/dev/null || true)
[ -z "$running" ] || [ "$new" != "$(label "$running" io.monoscope.worker-inputs || true)" ] || exit 0
[ "${1:-}" = now ] || due || exit 0 # `make deploy-worker` does not wait

# A new worker image serves reviews only after the canaries prove it on the host's guest. A failure is kept per
# image, so the timer does not rerun a known-bad build every two minutes; a fixed build has a new digest.
# :current already on $want means it passed and only the restart is pending, so later runs do not prove it again.
image_id() { docker image inspect --format '{{.Id}}' "$1" 2>/dev/null || true; }
if [ "$(image_id "$W:current")" != "$(image_id "$want")" ]; then
  failed=/var/lib/monoscope/canaries-failed-${want##*@sha256:}
  [ ! -f "$failed" ] || { say "keeping the current worker: $want failed its canaries ($failed)"; exit 0; }
  say "proving the canaries on $want before it serves reviews"
  mkdir -p /var/lib/monoscope
  if ! canaries "$want" /srv/monoscope/guest > "$failed.log" 2>&1; then
    mv "$failed.log" "$failed"
    report "Proof worker canaries failed: the worker stays on its current image" "$failed"
    say "canaries failed; keeping the current worker ($failed)"
    exit 1
  fi
  rm -f "$failed.log"
  docker tag "$want" "$W:current"
fi
say "tree $tree changes the worker (inputs ${new:-unlabelled})"
restart_when_idle
