// @vitest-environment node
import { describe, expect, it } from 'vitest';
import { createCanvas, loadImage } from '@napi-rs/canvas';
import { renderPng } from '../src/chart-cli';

describe('widget PNG render', () => {
  // widgetPng_layeredChart_rendersEveryPoint: a progressive series asked zrender for a second canvas, and the
  // render died (500 on /widget.png, 2026-12-25); given one, only the series' first chunk reached the PNG.
  it('renders a progressive series whole, not just its first chunk', async () => {
    const data = Array.from({ length: 5000 }, (_, i) => [i, 50]);
    const png = renderPng({
      echarts: { xAxis: { type: 'value', max: 5000 }, yAxis: { type: 'value', max: 100 }, series: [{ type: 'scatter', data, symbolSize: 6, itemStyle: { color: '#ff0000' } }] },
      width: 900, height: 300,
    });
    expect(await redPixels(png, 0.75)).toBeGreaterThan(0);
  });

  it('renders a series drawn on its own layer (zlevel), which needs a second canvas', async () => {
    const png = renderPng({
      echarts: { xAxis: { type: 'value', max: 10 }, yAxis: { type: 'value', max: 10 }, series: [{ type: 'line', data: [[0, 5], [10, 5]] }, { type: 'scatter', zlevel: 1, data: [[9, 5]], symbolSize: 20, itemStyle: { color: '#ff0000' } }] },
      width: 900, height: 300,
    });
    expect(await redPixels(png, 0.75)).toBeGreaterThan(0);
  });
});

// Pure-red pixels in the image from @fromX@ (a fraction of its width) to just short of its right edge.
const redPixels = async (png: Buffer, fromX: number) => {
  const image = await loadImage(png);
  const ctx = createCanvas(image.width, image.height).getContext('2d');
  ctx.drawImage(image, 0, 0);
  const { data: px } = ctx.getImageData(Math.floor(image.width * fromX), 0, Math.floor(image.width * (0.95 - fromX)), image.height);
  let red = 0;
  for (let i = 0; i < px.length; i += 4) if (px[i] > 200 && px[i + 1] < 80 && px[i + 2] < 80) red++;
  return red;
};
