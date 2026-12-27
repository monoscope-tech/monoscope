touch /etc/hosts
for entry in '127.0.0.1 localhost' '::1 localhost'; do
  grep -Fxq "$entry" /etc/hosts || printf '%s\n' "$entry" >> /etc/hosts
done
# asciinema (proof recordings) needs POSIX semaphores.
mkdir -p /dev/shm && mountpoint -q /dev/shm || mount -t tmpfs -o mode=1777,nosuid,nodev,size=64m tmpfs /dev/shm

# A private reflink of the repository disk. The guest never mounts another run's writable image.
if [ "$(cat /sys/block/vdb/serial 2>/dev/null)" = proof-cache ]; then
  mkdir -p /cache
  if mount -t ext4 -o noatime,nosuid,nodev /dev/vdb /cache; then
    install -d -o 1000 -g 1000 -m 700 /run/proof-cache /cache/packages
    rm -f /run/proof-cache/failed /run/proof-cache/clean
    # Keep packaged Cabal dependencies in the immutable guest. Only local additions use the disk.
    module="/lib/modules/$(uname -r)/kernel/fs/overlayfs/overlay.ko.gz"
    if ! grep -qw overlay /proc/filesystems && [ -f "$module" ]; then
      gzip -dc "$module" > /run/overlay.ko && insmod /run/overlay.ko
      rm -f /run/overlay.ko
    fi
    abi="$(/usr/local/bin/ghc --numeric-version)-$(getconf GNU_LIBC_VERSION | tr ' ' '-')-$(uname -m)"
    build=/cache/packages/$abi/$(/usr/local/bin/rustc --version | cut -d' ' -f2)
    if [ -d /root/.cabal/store ] && grep -qw overlay /proc/filesystems; then
      layer=/cache/packages/$abi
      install -d -o 1000 -g 1000 "$layer" "$layer/store" "$layer/work"
      mount -t overlay overlay -o "lowerdir=/root/.cabal/store,upperdir=$layer/store,workdir=$layer/work,index=off" /root/.cabal/store || touch /run/proof-cache/failed
    fi
    if [ "$(cat /sys/block/vdc/serial 2>/dev/null)" = proof-public ]; then
      mkdir -p /shared-cache
      mount -t ext4 -o ro,noload,nodev,nosuid /dev/vdc /shared-cache || touch /run/proof-cache/failed
    fi
    for path in .npm/_cacache .cache/uv .cache/pip .cache/go-build go/pkg/mod .cargo/registry .local/share/pnpm/store .cache/yarn .cache/mise .local/share/mise/installs .cache/proof-pg; do
      target="/home/review-agent/$path"
      setpriv --reuid=1000 --regid=1000 --clear-groups mkdir -p "$target" "/cache/packages/$path" || continue
      if [ -d "/shared-cache/$path" ] && grep -qw overlay /proc/filesystems; then
        work=/cache/work/$path
        mkdir -p "$work"
        mount -t overlay overlay -o "lowerdir=/shared-cache/$path,upperdir=/cache/packages/$path,workdir=$work,index=off" "$target" || touch /run/proof-cache/failed
      else
        mount --bind "/cache/packages/$path" "$target" || touch /run/proof-cache/failed
      fi
    done
    # One private PostgreSQL clone per template per boot. Later starts use a fresh copy.
    pg=/run/proof-pg
    templates=/cache/packages/.cache/proof-pg
    if [ -d "$templates" ] && [ "$(readlink -f "$templates")" = "$templates" ] && grep -qw overlay /proc/filesystems; then
      mkdir -p "$pg"
      if mount -t tmpfs -o nosuid,nodev,noexec,size=512m tmpfs "$pg"; then
        mkdir "$pg/upper" "$pg/work" "$pg/data"
        if mount -t overlay overlay -o "lowerdir=$templates,upperdir=$pg/upper,workdir=$pg/work,index=off,nosuid,nodev,noexec" "$pg/data"; then
          install -d -o 1000 -g 1000 -m 700 "$pg/used"
        fi
      fi
    fi
  fi
fi
# A restored checkout can retain these links even if the worker has evicted its disk.
build=${build:-/run/proof-build-cold}
install -d -o 1000 -g 1000 "$build/dist-newstyle" "$build/target"
ln -sfn "$build" /run/proof-build
