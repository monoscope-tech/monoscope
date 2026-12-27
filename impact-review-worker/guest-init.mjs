import { readFile } from 'node:fs/promises';

// Keep the pinned SDK's mount, network and trust setup. Fail the build on script drift.
const { ROOTFS_INIT_SCRIPT } = await import(new URL('./dist/src/alpine/init-scripts.js', import.meta.resolve('@earendil-works/gondolin/package.json')));
const cache = await readFile(new URL('./guest-init.sh', import.meta.url), 'utf8');
let init = ROOTFS_INIT_SCRIPT;
function replace(pattern, text) {
  const parts = init.split(pattern);
  if (parts.length !== 2) throw new Error(`Unexpected Gondolin init at ${pattern}`);
  init = parts.join(text);
}

// Serial directory listings slow down even a headless microVM. Mount private disks
// while the SDK brings up networking, then join before sandboxd can accept commands.
replace(/log "\[init\] \/dev entries:"\n(?:(?: *log(?:_cmd)? .*|if \[ -d .*virtio-ports \]; then|else|fi)?\n)*(?=if modprobe virtio_console)/, `(
  PATH=/usr/local/bin:$PATH
${cache}
) &
cache_pid=$!
`);
replace('\nsetup_mitm_ca\n', '\nsetup_mitm_ca\nwait "$cache_pid"\n');

// Only reuse an unchanged CA already trusted by the checkpoint's system bundle.
replace('if cp "${mitm_ca_cert}"', `if ! (cmp -s "$mitm_ca_cert" "$mitm_ca_install" &&
        openssl verify -no-CApath -no-CAstore -CAfile "$system_ca_bundle" "$mitm_ca_cert" >/dev/null 2>&1) &&
        cp "$mitm_ca_cert"`);
export default init;
