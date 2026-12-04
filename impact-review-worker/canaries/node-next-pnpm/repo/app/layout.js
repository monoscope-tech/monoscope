import sharp from 'sharp';

export const metadata = { title: 'Canary' };
// The favicon goes through sharp, so the canary fails when sharp's native binary did not install.
const favicon = await sharp({ create: { width: 1, height: 1, channels: 3, background: '#2f6fed' } }).png().toBuffer();

export default function RootLayout({ children }) {
  return <html lang="en"><head><link rel="icon" href={`data:image/png;base64,${favicon.toString('base64')}`} /></head><body>{children}</body></html>;
}
