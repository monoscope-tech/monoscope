#!/bin/sh
# POSIX sh: docs pipe this into `sh`, which is dash on Debian/Ubuntu.
set -eu

REPO="monoscope-tech/monoscope"
INSTALL_DIR="${MONOSCOPE_INSTALL_DIR:-$HOME/.local/bin}"
BINARY="monoscope"

info()    { printf '\033[1;34m%s\033[0m\n' "$*"; }
success() { printf '\033[1;32m%s\033[0m\n' "$*"; }
error()   { printf '\033[1;31merror: %s\033[0m\n' "$*" >&2; exit 1; }

detect_platform() {
  local os arch
  os="$(uname -s)"
  arch="$(uname -m)"
  case "$os" in
    Linux)  os="linux" ;;
    Darwin) os="darwin" ;;
    *)      error "Unsupported OS: $os" ;;
  esac
  case "$arch" in
    x86_64|amd64)  arch="x86_64" ;;
    arm64|aarch64) arch="arm64" ;;
    *)             error "Unsupported architecture: $arch" ;;
  esac
  echo "${os}-${arch}"
}

get_latest_version() {
  local url="https://api.github.com/repos/${REPO}/releases/latest"
  curl -fsSL "$url" | grep -o '"tag_name": *"v[^"]*"' | grep -o 'v[^"]*' \
    || error "Could not find latest release"
}

get_installed_version() {
  local bin="${INSTALL_DIR}/${BINARY}"
  if [ -x "$bin" ]; then
    "$bin" --version 2>/dev/null | sed -nE 's/^monoscope v?([0-9]+(\.[0-9]+)*).*$/v\1/p' | head -1 || true
  fi
}

tmpdir=""

cleanup() { [ -z "$tmpdir" ] || rm -rf "$tmpdir"; }
trap cleanup EXIT

main() {
  local platform version="" current_version archive_name download_url checksum_url api_url commit force=0

  for arg in "$@"; do
    case "$arg" in
      --force|-f) force=1 ;;
      *) [ -n "$version" ] || version="v${arg#v}" ;;
    esac
  done

  platform="$(detect_platform)"
  info "Detected platform: ${platform}"

  if [ -z "$version" ]; then
    info "Fetching latest release..."
    version="$(get_latest_version)"
  fi
  info "Version: ${version}"

  current_version="$(get_installed_version)"
  if [ -n "$current_version" ]; then
    if [ "$current_version" = "$version" ] && [ "$force" -eq 0 ]; then
      success "${BINARY} ${version} is already installed and up to date."
      exit 0
    fi
    info "Updating ${BINARY} ${current_version} → ${version}..."
  fi

  archive_name="monoscope-${platform}.tar.gz"
  download_url="https://github.com/${REPO}/releases/download/${version}/${archive_name}"
  checksum_url="https://github.com/${REPO}/releases/download/${version}/checksums.txt"

  tmpdir="$(mktemp -d)"

  info "Downloading ${archive_name}..."
  curl -fSL --progress-bar -o "${tmpdir}/${archive_name}" "$download_url" \
    || error "Failed to download ${download_url}"

  info "Verifying checksum..."
  curl -fsSL -o "${tmpdir}/checksums.txt" "$checksum_url" \
    || error "Failed to download checksums"

  # The checksums are signed keylessly by this repository's release workflow for this exact tag. The tag's own copy
  # of that workflow signs, so the commit it ran at must also be on master.
  if command -v cosign >/dev/null 2>&1; then
    info "Verifying signature..."
    api_url="https://api.github.com/repos/${REPO}"
    { commit="$(curl -fsSL -H 'Accept: application/vnd.github.sha' "${api_url}/commits/refs/tags/${version}")" &&
      curl -fsSL "${api_url}/compare/refs/heads/master...${commit}" | grep '"ahead_by": *0,' >/dev/null; } \
      || error "Could not confirm with GitHub that ${version} is on master"
    { curl -fsSL -o "${tmpdir}/checksums.txt.sigstore.json" "${checksum_url}.sigstore.json" &&
      cosign verify-blob --bundle "${tmpdir}/checksums.txt.sigstore.json" \
        --certificate-oidc-issuer https://token.actions.githubusercontent.com \
        --certificate-identity "https://github.com/${REPO}/.github/workflows/cli-release.yml@refs/tags/${version}" \
        --certificate-github-workflow-sha "$commit" \
        "${tmpdir}/checksums.txt" >/dev/null 2>&1; } \
      || error "Signature verification failed: ${version}'s checksums were not signed by its release workflow"
  else
    info "cosign not found; skipping signature verification (checksum only)"
  fi

  (cd "$tmpdir" && grep "$archive_name" checksums.txt | sha256sum -c --quiet 2>/dev/null) \
    || (cd "$tmpdir" && grep "$archive_name" checksums.txt | shasum -a 256 -c --quiet 2>/dev/null) \
    || error "Checksum verification failed"

  info "Extracting..."
  tar -xzf "${tmpdir}/${archive_name}" -C "$tmpdir"

  mkdir -p "$INSTALL_DIR"
  mv "${tmpdir}/${BINARY}" "${INSTALL_DIR}/${BINARY}"
  chmod +x "${INSTALL_DIR}/${BINARY}"

  if [ -n "$current_version" ]; then
    success "Updated ${BINARY} ${current_version} → ${version} at ${INSTALL_DIR}/${BINARY}"
  else
    success "Installed ${BINARY} ${version} to ${INSTALL_DIR}/${BINARY}"
  fi

  if ! echo "$PATH" | tr ':' '\n' | grep -qx "$INSTALL_DIR"; then
    echo ""
    info "Add ${INSTALL_DIR} to your PATH:"
    echo "  export PATH=\"${INSTALL_DIR}:\$PATH\""
    echo ""
    echo "Add this to your shell profile (~/.bashrc, ~/.zshrc, etc.)"
  fi

  echo ""
  info "Run 'monoscope --help' to get started"
}

main "$@"
