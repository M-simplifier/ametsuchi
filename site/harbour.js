"use strict";

// Artwork for the train window. The camera looks down +Z. Shapes in the
// foreground use the same metre coordinates as the sight-line calculation.
(() => {
  const TAU = 2 * Math.PI;
  const SKYLINE = 0.419;
  const mix = (a, b, t) => a + (b - a) * t;

  function noise(n) {
    const value = Math.sin(49.8 + n * 78.233) * 43758.5453;
    return value - Math.floor(value);
  }

  function paint(context, points, colour, line = 0) {
    context.beginPath();
    context.moveTo(points[0][0], points[0][1]);
    for (const point of points.slice(1)) context.lineTo(point[0], point[1]);
    if (line) {
      context.lineWidth = line;
      context.strokeStyle = colour;
      context.stroke();
    } else {
      context.closePath();
      context.fillStyle = colour;
      context.fill();
    }
  }

  function tint(context, x, y, radiusX, radiusY, colour) {
    context.beginPath();
    context.ellipse(x, y, radiusX, radiusY, 0, 0, TAU);
    context.fillStyle = colour;
    context.fill();
  }

  class WindowView {
    constructor(canvas) {
      this.canvas = canvas;
      this.context = canvas.getContext("2d", { alpha: false });
      this.yawSin = 12 / Math.hypot(12, 60);
      this.yawCos = 60 / Math.hypot(12, 60);
      this.eye = 6;
      this.grain = this.context ? this.makeGrain() : null;
    }

    makeGrain() {
      const texture = document.createElement("canvas");
      texture.width = texture.height = 128;
      const background = texture.getContext("2d");
      const image = background.createImageData(128, 128);
      for (let pixel = 0; pixel < image.data.length; pixel += 4) {
        const value = noise(pixel / 4) > 0.51 ? 255 : 0;
        image.data[pixel] = image.data[pixel + 1] = image.data[pixel + 2] = value;
        image.data[pixel + 3] = Math.floor(noise(pixel + 17011) * 23);
      }
      background.putImageData(image, 0, 0);
      return this.context.createPattern(texture, "repeat");
    }

    resize() {
      const size = this.canvas.getBoundingClientRect();
      const ratio = Math.min(window.devicePixelRatio || 1, 1.65);
      const width = Math.max(1, Math.round(size.width * ratio));
      const height = Math.max(1, Math.round(size.height * ratio));
      if (this.canvas.width !== width || this.canvas.height !== height) {
        this.canvas.width = width;
        this.canvas.height = height;
      }
      this.context.setTransform(ratio, 0, 0, ratio, 0, 0);
      this.w = size.width;
      this.h = size.height;
      this.horizon = this.h * SKYLINE;
      this.focal = Math.max(this.w * 0.51, this.h * 0.995);
    }

    relative([x, y, z]) {
      const sideways = x - this.x;
      return [sideways * this.yawCos - z * this.yawSin,
        y - this.eye, sideways * this.yawSin + z * this.yawCos];
    }

    image([x, y, z]) {
      const scale = this.focal / z;
      return [this.w * 0.5 + x * scale, this.horizon - y * scale, scale];
    }

    point(point) {
      const relative = this.relative(point);
      return relative[2] >= 1.5 ? this.image(relative) : null;
    }

    polygon(vertices, colour) {
      const points = vertices.map((point) => this.relative(point));
      const clipped = [];
      const near = 1.5;
      let previous = points[points.length - 1];
      for (const point of points) {
        const inside = point[2] >= near;
        if (inside !== (previous[2] >= near)) {
          const t = (near - previous[2]) / (point[2] - previous[2]);
          clipped.push([mix(previous[0], point[0], t), mix(previous[1], point[1], t), near]);
        }
        if (inside) clipped.push(point);
        previous = point;
      }
      if (clipped.length >= 3) paint(this.context, clipped.map((point) => this.image(point)), colour);
    }

    line(vertices, colour, thickness = 1) {
      const screen = vertices.map((point) => this.point(point));
      if (screen.every(Boolean)) paint(this.context, screen, colour, thickness);
    }

    dot(x, y, z, radius, colour, squish = 1) {
      const projected = this.point([x, y, z]);
      if (!projected) return;
      const [u, v, scale] = projected;
      if (u < -35 || u > this.w + 35 || v < -30 || v > this.h + 35) return;
      tint(this.context, u, v, Math.max(0.34, radius * scale), Math.max(0.31, radius * scale * squish), colour);
    }

    render(config, design, time, illuminated, clears) {
      if (!this.context) return;
      this.resize();
      if (!this.w || !this.h) return;
      this.design = design;
      this.config = config;
      this.time = time;
      this.x = config.trainSpeed * (time - config.referenceTime);
      this.eye = config.beaconY;
      this.context.lineJoin = "round";
      this.context.lineCap = "round";
      paintSkies(this);
      paintOcean(this);
      paintHeadlands(this);
      paintIsland(this, illuminated);
      paintLand(this);
      paintStreet(this);
      const cartZ = Math.min(design.depth - 7 + 1.7 * time, clears ? Infinity : design.depth - 1.69);
      const actors = [
        { z: design.depth + 2.85, draw: () => paintHouse(this, true) },
        { z: design.depth + 2.80, draw: () => paintHouse(this, false) },
        { z: cartZ + 0.9, draw: () => paintCart(this, design.centre, cartZ) },
        { z: 14.8, draw: () => paintTree(this, -9.1, 14.8, 3.45, 317) },
        { z: 19.1, draw: () => paintTree(this, 25.25, 19.1, 3.75, 880) }
      ];
      actors.sort((left, right) => right.z - left.z);
      actors.forEach(({ draw }) => draw());
      paintForeground(this);
      const ctx = this.context;
      ctx.save();
      ctx.globalCompositeOperation = "soft-light";
      ctx.fillStyle = this.grain;
      ctx.fillRect(0, 0, this.w, this.h);
      ctx.restore();
    }
  }

  function paintSkies(view) {
    const { context: ctx, w, h, horizon, x } = view;
    const sky = ctx.createLinearGradient(0, 0, 0, horizon);
    sky.addColorStop(0, "#5ba3ca");
    sky.addColorStop(0.57, "#a4cbd7");
    sky.addColorStop(1, "#e3ebe4");
    ctx.fillStyle = sky;
    ctx.fillRect(0, 0, w, h);

    const sun = ctx.createRadialGradient(w * 0.085, -h * 0.03, 0, w * 0.085, -h * 0.03, w * 0.42);
    sun.addColorStop(0, "rgba(255,245,197,.61)");
    sun.addColorStop(0.42, "rgba(255,242,201,.15)");
    sun.addColorStop(1, "rgba(255,242,201,0)");
    ctx.fillStyle = sun;
    ctx.fillRect(0, 0, w, horizon);

    const clouds = [
      [-0.07, 0.107, 0.18, 0.035], [0.17, 0.22, 0.14, 0.023],
      [0.39, 0.08, 0.08, 0.023], [0.65, 0.14, 0.12, 0.026],
      [0.89, 0.092, 0.13, 0.043], [1.025, 0.19, 0.095, 0.024],
      [0.49, 0.29, 0.12, 0.016], [0.025, 0.316, 0.09, 0.012],
      [0.79, 0.325, 0.085, 0.01]
    ];
    clouds.forEach(([left, top, spread, height], i) => {
      for (let part = 0; part < 11; part++) {
        const along = (part + noise(i * 40 + part)) / 10 - 0.5;
        const u = (left + spread * along * 1.65) * w - x * (0.41 + 0.06 * i);
        const v = (top + (noise(i * 15 + part + 11) - 0.5) * height) * h;
        const r = w * spread * (0.22 + 0.39 * noise(part * 4 + i));
        const s = h * height * (0.32 + 0.75 * noise(part * 4 + i + 68));
        ctx.save();
        ctx.translate(u, v);
        ctx.scale(r, s);
        const puff = ctx.createRadialGradient(0.03, -0.16, 0.05, 0, 0, 1);
        puff.addColorStop(0, part % 3 ? "rgba(250,247,221,.46)" : "rgba(255,252,232,.75)");
        puff.addColorStop(0.54, "rgba(249,245,224,.26)");
        puff.addColorStop(1, "rgba(246,241,223,0)");
        ctx.fillStyle = puff;
        ctx.fillRect(-1, -1, 2, 2);
        ctx.restore();
      }
    });
  }

  function paintOcean(view) {
    const { context: ctx, w, h, horizon, time, x } = view;
    const sea = ctx.createLinearGradient(0, horizon, 0, horizon + h * 0.39);
    sea.addColorStop(0, "#3f87a9");
    sea.addColorStop(0.5, "#4e9ba9");
    sea.addColorStop(0.85, "#67aeb0");
    sea.addColorStop(1, "#82bfba");
    ctx.fillStyle = sea;
    ctx.fillRect(0, horizon, w, h - horizon);

    const light = ctx.createLinearGradient(w * 0.17, horizon, w * 0.83, horizon);
    light.addColorStop(0, "rgba(230,232,185,0)");
    light.addColorStop(0.37, "rgba(230,232,185,.20)");
    light.addColorStop(0.55, "rgba(236,239,205,.23)");
    light.addColorStop(1, "rgba(236,239,205,0)");
    ctx.fillStyle = light;
    ctx.fillRect(0, horizon, w, h - horizon);
    ctx.lineWidth = 1;
    const groups = ["#dbe8cf", "#c1decf", "#91c3bd", "#367e92", "#387e93", "#f5f3d3"];
    for (let layer = 0; layer < groups.length; layer++) {
      ctx.beginPath();
      for (let i = 0; i < 155; i++) {
        const j = 330 + i * 7 + layer;
        const depth = Math.pow(noise(j + 419), 1.68);
        const band = Math.sin(time * 3.1 + i) * (0.27 + depth);
        const position = (noise(j + 19) * (w + 46) - 23 + w - x * (0.7 + depth)) % (w + 46);
        const v = horizon + 0.6 + depth * h * 0.27 + band;
        const sparkle = (0.85 + 0.15 * Math.sin(time * 5 + j)) * (2 + 19 * depth);
        const length = sparkle * (0.28 + noise(j + 7) * (layer === 5 ? 0.79 : 2.65));
        ctx.moveTo(position, v);
        ctx.lineTo(position + length, v + (noise(j) - 0.5) * 1.15);
      }
      ctx.globalAlpha = layer === 5 ? 0.52 : 0.32;
      ctx.strokeStyle = groups[layer];
      ctx.stroke();
    }
    ctx.globalAlpha = 1;
    for (let i = 0; i < 48; i++) {
      const depth = 0.045 + noise(i + 44) * 0.167;
      const u = (0.07 + noise(i * 5 + 807) * 0.69) * w - x * 1.2;
      const v = horizon + h * depth;
      const pulse = 0.65 + 0.34 * Math.sin(time * (1.2 + noise(i) * 3) + i);
      const r = pulse * (0.72 + noise(i + 138) * 5.1);
      paint(ctx, [[u - 2.2 * r, v], [u - r * 0.24, v - r * 0.25],
        [u, v - r * 0.87], [u + r * 0.28, v - r * 0.25], [u + 2.3 * r, v],
        [u + r * 0.3, v + r * 0.2], [u, v + r * 0.8], [u - r * 0.3, v + r * 0.2]],
      "rgba(255,248,217,.77)");
    }
  }

  function paintHeadlands(view) {
    const { context: ctx, w, h, horizon, x } = view;
    const farLeft = [[-0.4, 0.121], [-0.24, 0.09], [-0.12, 0.107], [-0.06, 0.095], [0.03, 0.081],
      [0.09, 0.089], [0.14, 0.069], [0.18, 0.076], [0.23, 0.048], [0.27, 0.053],
      [0.32, 0.027], [0.37, 0.028], [0.42, 0.009]];
    const left = [[-0.37, 0.086], [-0.18, 0.076], [-0.11, 0.055], [-0.049, 0.063],
      [0.003, 0.068], [0.036, 0.055], [0.076, 0.057], [0.11, 0.033],
      [0.165, 0.027], [0.197, 0.014], [0.235, 0.014], [0.28, 0.001]];
    const farRight = [[0.55, 0.001], [0.59, 0.013], [0.66, 0.021], [0.7, 0.039],
      [0.749, 0.047], [0.79, 0.069], [0.833, 0.079], [0.891, 0.066],
      [0.95, 0.103], [1.014, 0.096], [1.06, 0.135], [1.21, 0.145], [1.4, 0.2]];
    const right = [[0.68, -0.008], [0.711, 0.008], [0.757, 0.013], [0.797, 0.043],
      [0.828, 0.054], [0.882, 0.097], [0.919, 0.106], [0.953, 0.096], [1.008, 0.111],
      [1.051, 0.094], [1.13, 0.114], [1.24, 0.18], [1.4, 0.18]];
    for (const [line, low, shift, colour] of [
      [farLeft, 0.003, 0.48, "#799eac"], [farRight, 0.006, 0.58, "#80a5b2"],
      [left, 0.011, 1.05, "#568698"], [right, 0.017, 1.72, "#527e88"]
    ]) {
      const positions = line.map(([u, v]) => [w * u - x * shift, horizon - h * v]);
      const coast = positions.map(([u], i) => [u, horizon + h * low + 1.4 * Math.sin(i * 1.87)]);
      paint(ctx, [...positions, ...coast.reverse()], colour);
      const slope = positions.map(([u, v], i) => [u, mix(v, horizon + h * low, 0.24 + noise(i + 380) * 0.32)]);
      paint(ctx, [...slope, ...positions.slice().reverse()], "rgba(197,219,209,.20)");
      paint(ctx, coast, "rgba(238,238,214,.43)", 0.7);
    }
    const sail = view.point([36 + view.time * 0.13, -0.92, 86]);
    if (!sail) return;
    const [u, v, s] = sail;
    paint(ctx, [[u - s * 0.545, v], [u + s * 0.5, v], [u + s * 0.75, v - s * 0.15],
      [u - s * 0.72, v - s * 0.13]], "#6e6562");
    paint(ctx, [[u - s * 0.11, v - s * 0.19], [u - s * 0.11, v - s * 1.72],
      [u + s * 0.46, v - s * 0.26]], "#e8e5d0");
  }

  function ring(x, y, z, radius, count = 16) {
    return Array.from({ length: count }, (_, i) => {
      const angle = TAU * i / count;
      return [x + Math.cos(angle) * radius, y, z + Math.sin(angle) * radius];
    });
  }

  function lathe(view, x, z, bottoms, palette) {
    for (let i = 1; i < bottoms.length; i++) {
      const [bottom, lowWidth] = bottoms[i - 1];
      const [top, highWidth] = bottoms[i];
      const lower = ring(x, bottom, z, lowWidth);
      const upper = ring(x, top, z, highWidth);
      const faces = lower.map((point, side) => {
        const next = (side + 1) % lower.length;
        return { points: [point, lower[next], upper[next], upper[side]],
          depth: view.relative(point)[2] + view.relative(lower[next])[2],
          shade: Math.min(palette.length - 1, Math.floor((0.5 + 0.499 * Math.cos(TAU * side / lower.length)) * palette.length)) };
      });
      faces.sort((a, b) => b.depth - a.depth);
      faces.forEach(({ points, shade }) => view.polygon(points, palette[shade]));
    }
  }

  function paintIsland(view, lit) {
    const { beaconX: x, beaconY: y, beaconZ: z } = view.config;
    view.polygon(ring(x - 0.53, -0.57, z, 4.1), "#d5d9bd");
    view.polygon(ring(x - 0.62, -0.51, z, 3.9), "#70958e");
    const stones = [[-2.61, 0, 0.91], [0.8, 1.5, 1.13], [-0.9, 0.1, 1.8],
      [1.13, -0.8, 1.2], [-2, -1.42, 0.84], [0.1, -2.29, 1.23], [2.2, -0.9, 0.96]];
    for (const [dx, dz, radius] of stones) {
      view.polygon(ring(x + dx, -0.12, z + dz, radius, 6), "#92947c");
      view.polygon(ring(x + dx - 0.25, 0.14, z + dz + 0.18, radius * 0.72, 7), "#b8b099");
      view.polygon(ring(x + dx - 0.25, 0.18, z + dz + 0.22, radius * 0.53, 6), "#819477");
    }
    lathe(view, x, z, [[0.03, 1.08], [0.52, 1.08], [0.76, 0.89]], ["#e0cbae", "#c1b295", "#9b9986"]);
    lathe(view, x, z, [[0.55, 0.80], [y - 0.65, 0.49]], ["#fff0cc", "#e8d7b4", "#b5baa2", "#a29f89"]);
    const angle = -1.64;
    for (const v of [2.22, 3.75]) {
      const front = z + 0.68 * Math.sin(angle);
      const u = x + 0.65 * Math.cos(angle);
      view.polygon([[u - 0.085, v, front], [u + 0.085, v, front],
        [u + 0.085, v + 0.29, front], [u - 0.085, v + 0.29, front]], "#537176");
    }
    lathe(view, x, z, [[y - 0.69, 0.52], [y - 0.51, 0.75], [y - 0.41, 0.75]], ["#a66548", "#935c48", "#6b4a42"]);
    lathe(view, x, z, [[y - 0.41, 0.50], [y + 0.43, 0.50]], ["#a7c6b3", "#51898e", "#396371", "#244b5a"]);
    const rails = ring(x, y - 0.37, z, 0.68);
    view.line([...rails, rails[0]], "#345459", 1);
    ring(x, y + 0.44, z, 0.47, 8).forEach((point) => {
      view.line([point, [point[0], y - 0.38, point[2]]], "#52605a", 1.25);
    });
    lathe(view, x, z, [[y + 0.4, 0.59], [y + 0.54, 0.64], [y + 1.02, 0.13], [y + 1.12, 0]], ["#db9463", "#b56f52", "#884c40", "#704243"]);
    const light = view.point([x, y, z]);
    if (!lit || !light) return;
    const [u, v, scale] = light;
    const ctx = view.context;
    const r = Math.max(5, scale * 0.84);
    const glow = ctx.createRadialGradient(u, v, 0, u, v, r);
    glow.addColorStop(0, "rgba(255,249,194,0.92)");
    glow.addColorStop(0.27, "rgba(255,235,148,0.54)");
    glow.addColorStop(1, "rgba(255,231,147,0)");
    ctx.fillStyle = glow;
    ctx.fillRect(u - r, v - r, 2 * r, 2 * r);
    const star = Math.max(3, scale * 0.39);
    paint(ctx, [[u - star, v], [u - star * 0.16, v - star * 0.16], [u, v - star * 0.83],
      [u + star * 0.16, v - star * 0.16], [u + star, v], [u + star * 0.16, v + star * 0.16],
      [u, v + star * 0.83], [u - star * 0.16, v + star * 0.16]], "#fff9cf");
  }

  function flat(view, points, colour, y = 0) {
    view.polygon(points.map(([x, z]) => [x, y, z]), colour);
  }

  function paintLand(view) {
    const { context: ctx, w, h, horizon } = view;
    const coast = [[-145, 45], [-70, 46], [-51, 49], [-37, 51], [-26, 53], [-14, 51],
      [-2, 50], [8, 51], [20, 53], [34, 51], [45, 49], [73, 45], [145, 43]];
    for (const [offset, colour] of [
      [1.55, "#b4cec1"], [0.92, "#e9e2c3"], [0.52, "#c9c9ab"]
    ]) {
      flat(view, [[-145, 2], ...coast.map(([x, z]) => [x, z + offset]), [145, 2]], colour, -0.04);
    }
    const turf = ctx.createLinearGradient(w * 0.45, horizon, w * 0.7, h);
    turf.addColorStop(0, "#b6be94");
    turf.addColorStop(0.5, "#b1b88b");
    turf.addColorStop(1, "#888e65");
    flat(view, [[-145, 2], ...coast, [145, 2]], turf);
    flat(view, [[-110, 8], [-70, 23], [-32, 36], [-19, 49], [-4, 47], [-15, 37],
      [-14, 30], [-46, 28], [-19, 12], [-30, 5]], "#8da181");
    flat(view, [[12, 7], [20, 11], [29, 21], [27, 32], [45, 46], [83, 44],
      [72, 31], [51, 25], [46, 15], [71, 5]], "#a1ac79");
    flat(view, [[-81, 27], [-61, 37], [-42, 43], [-24, 48], [-50, 46]], "#aab791");
    flat(view, [[13, 45], [30, 47], [51, 45], [63, 40], [42, 42]], "#c0bd92");
    for (let i = 0; i < 490; i++) {
      const u = -83 + 166 * noise(i + 37);
      const z = 9 + 39 * noise(i + 5882);
      const r = 0.02 + noise(i + 77) * 0.11;
      view.dot(u, 0.01, z, r, ["#b9c491", "#adad7c", "#8a9e76", "#d1c491"][i % 4], 0.46);
    }
    for (let i = 0; i < 105; i++) {
      const z = 12 + noise(i + 370) * 35;
      const sign = i % 2 ? 1 : -1;
      const u = view.design.centre + sign * (4 + noise(i + 1117) * 49);
      const growth = 0.1 + noise(i * 5 + 778) * 0.13;
      const tone = ["#83936a", "#a4af7d", "#c3c48f", "#768d6b"][i % 4];
      view.line([[u - growth * 0.5, 0, z], [u - growth * 0.58, growth, z],
        [u - growth * 0.22, 0, z], [u + growth * 0.08, growth * 1.13, z],
        [u + growth * 0.2, 0, z], [u + growth * 0.49, growth * 0.78, z]],
      tone, 0.89);
    }
    const cottages = [
      [-31, 45.6, 3.4, 2.3, "#d8cfab"], [-27.1, 46.4, 3.2, 2.8, "#e0d4b0"],
      [-40, 43.8, 3.2, 1.8, "#c6c3a2"], [31, 46.7, 3.5, 2.15, "#e2d3ad"],
      [36.4, 47.2, 4.1, 2.4, "#decbaa"], [42.5, 44.7, 3.3, 1.9, "#c8c4a4"]
    ];
    cottages.sort((a, b) => b[1] - a[1]);
    cottages.forEach(([x, z, width, height, wall], i) => {
      block(view, x, 0, z, width, height, 2, [wall, "#b3b296", "#ccc2a4"]);
      view.polygon([[x - 0.15, height, z - 0.12], [x + width + 0.15, height, z - 0.12],
        [x + width - 0.07, height + 1.01, z + 0.86], [x + 0.09, height + 1.01, z + 0.86]],
      ["#a48173", "#ae876f", "#9d7b71"][i % 3]);
      front(view, x + 0.66, 0.8, z - 0.011, 0.39, 0.49, "#748887");
      front(view, x + width - 0.97, 0.8, z - 0.011, 0.39, 0.49, "#748887");
    });
  }

  function paintStreet(view) {
    const { depth: z, centre, width } = view.design;
    const side = width / 2;
    const road = [[centre - 3.75, 8], [centre - 3.3, 13], [centre - side - 0.13, z - 1],
      [centre - side, z + 7], [centre - 1.33, 50], [centre + 1.2, 50],
      [centre + side, z + 7], [centre + side + 0.16, z - 1], [centre + 3.2, 13], [centre + 3.6, 8]];
    flat(view, road, "#9d9e76", 0.011);
    flat(view, road.map(([x, depth]) => [mix(centre, x, 0.91), depth]), "#d5bf95", 0.012);
    flat(view, [[centre - 3.65, 9.4], [centre - side - 0.15, z - 0.1], [centre + side, z + 6],
      [centre - 0.5, 49.2], [centre + 0.75, 49.6], [centre + side, z + 3],
      [centre + 2, 12.5]], "#dac69f", 0.013);
    flat(view, [[-105, z - 1.4], [centre - side - 0.02, z - 1.3], [centre - side + 0.05, z + 0.2],
      [-80, z + 0.54]], "#cbc29f", 0.016);
    flat(view, [[centre + side, z - 1.4], [105, z - 1.9], [100, z + 0.5],
      [centre + side, z + 0.1]], "#c1ba99", 0.016);
    for (let i = 0; i < 112; i++) {
      const depth = 10 + noise(i + 702) * 36;
      const span = depth < z - 1 ? mix(3.45, side, Math.min(1, (depth - 8) / Math.max(1, z - 8))) : side;
      const x = centre + noise(1091 + i) * span * 1.76 - span * 0.88;
      view.dot(x, 0.02, depth, 0.024 + noise(i) * 0.059, ["#b6a88a", "#c3b08d", "#e2cdab"][i % 3], 0.48);
    }
    for (const direction of [-1, 1]) {
      const edge = centre + direction * side;
      flat(view, [[edge, z + 0.15], [edge + direction * 11.8, z - 0.1],
        [edge + direction * 11.8 + 2.9, z + 4.4], [edge + 4.45, z + 9],
        [edge + 0.95, z + 7]], "rgba(56,68,57,.26)", 0.02);
    }
    for (let i = 0; i < 42; i++) {
      const sign = i < 21 ? -1 : 1;
      const x = centre + sign * (side + 0.54 + noise(i + 372) * 17);
      const depth = z - 1.81 - noise(i + 94) * 1.02;
      flowers(view, x, 0.02, depth, 0.22, 0.20, 811 + i * 45, 11);
    }
  }

  function front(view, x, y, z, width, height, colour) {
    view.polygon([[x, y, z], [x + width, y, z], [x + width, y + height, z], [x, y + height, z]], colour);
  }

  function block(view, x, y, z, width, height, length, [light, side, top]) {
    const far = z + length;
    const right = x + width;
    view.polygon([[x, y, z], [x, y, far], [x, y + height, far], [x, y + height, z]], side);
    view.polygon([[right, y, z], [right, y, far], [right, y + height, far], [right, y + height, z]], side);
    if (y + height < view.eye) {
      flat(view, [[x, z], [x, far], [right, far], [right, z]], top, y + height);
    }
    front(view, x, y, z, width, height, light);
  }

  const BLOOMS = ["#f2c167", "#f2db8b", "#f2eee1", "#e2868a", "#c45c74", "#e99372", "#cc6f87", "#e7a9b6"];
  const LEAVES = ["#57774f", "#78935b", "#506e47", "#72935e", "#879b5f"];

  function flowers(view, x, bottom, z, reach, height, seed, count) {
    for (let i = 0; i < count; i++) {
      const n = seed + i * 9;
      const depth = z + (noise(n + 12) - 0.5) * reach * 0.62;
      const root = x + (noise(n + 91) - 0.5) * reach * 2;
      const tip = bottom + height * (0.31 + 0.81 * noise(n + 8));
      const drift = (noise(n + 74) - 0.5) * height * 0.8 + Math.sin(view.time * 2.35 + n) * 0.017;
      const green = LEAVES[(i + seed) % LEAVES.length];
      view.line([[root, bottom, depth], [root + drift, tip, depth - 0.005]], green, 0.95);
      for (const sign of [-1, 1]) {
        const lx = root + drift * 0.5 + sign * height * 0.13;
        view.dot(lx, mix(bottom, tip, 0.37 + (i % 3) * 0.16), depth - 0.014,
          0.03 + 0.09 * height * noise(n + sign), green, 0.6);
      }
      if (noise(n + 6) > 0.3) {
        const radius = (height * 0.12 + 0.015) * (0.66 + noise(n + 4) * 0.49);
        const colour = BLOOMS[(i + seed) % BLOOMS.length];
        view.dot(root + drift - radius * 0.51, tip - radius * 0.20, depth - 0.018, radius, colour, 0.78);
        view.dot(root + drift + radius * 0.57, tip + radius * 0.05, depth - 0.018, radius * 0.75, colour, 0.92);
        view.dot(root + drift + radius * 0.12, tip - radius * 0.3, depth - 0.025, radius * 0.31, "#e6b255");
      }
    }
  }

  function paintTree(view, x, z, height, seed) {
    const shadow = ring(x + 1.73, 0.024, z + 1.81, 1.02, 16).map(([a, b, c]) => [a * 2 - x - 1.47, b, c]);
    view.polygon(shadow, "rgba(62,81,65,.15)");
    const lean = seed % 2 ? 0.58 : -0.57;
    view.polygon([[x - 0.12, 0, z], [x + 0.13, 0, z], [x + lean * 0.53 + 0.078, height * 0.63, z],
      [x + lean + 0.046, height * 0.96, z + 0.11], [x + lean - 0.05, height * 0.96, z + 0.11],
      [x + lean * 0.53 - 0.084, height * 0.61, z]], "#7f745b");
    view.line([[x - 0.065, 0.04, z - 0.014], [x + lean * 0.5 - 0.05, height * 0.6, z - 0.015],
      [x + lean - 0.02, height * 0.89, z]], "#a49969", 1.6);
    const crowns = [
      [-0.83, 0.72, 0.32, 0.73], [0.62, 0.75, 0.38, 0.78],
      [-0.17, 0.91, 0.39, 0.92], [0.57, 0.94, -0.33, 0.78],
      [-0.57, 1.01, -0.18, 0.68], [0.02, 1.12, -0.42, 0.62]
    ];
    const leaf = ["#527c63", "#63836a", "#6e9370", "#809e75", "#97ab7c", "#aab789", "#afbe84"];
    crowns.forEach(([reach, rise, back, spread], branch) => {
      const centre = x + lean * 0.77 + reach;
      view.line([[x + lean * 0.51, height * 0.53, z],
        [mix(x, centre, 0.58), height * (rise - 0.11), z + back * 0.7],
        [centre, height * rise, z + back]], "#6f7459", 1.95);
      for (let i = 0; i < 36; i++) {
        const n = seed + branch * 153 + i;
        const angle = noise(n + 574) * TAU;
        const radius = Math.sqrt(noise(n + 1862)) * spread;
        const sway = Math.sin(view.time * 2.17 + branch * 0.6) * 0.027;
        const top = height * rise + Math.sin(angle) * radius * 0.52;
        const u = centre + Math.cos(angle) * radius + sway;
        const d = z + back + noise(n + 91) * 0.61;
        const shade = Math.floor(noise(n + 74) * leaf.length);
        view.dot(u, top, d, 0.10 + noise(n + 680) * 0.19, leaf[shade], 0.69);
        if (i % 4 === 0) view.dot(u - 0.14, top + 0.059, d - 0.06, 0.064, "#b7c18c", 0.64);
      }
    });
    flowers(view, x - 0.05, 0.021, z - 0.14, 0.72, 0.42, seed + 85, 27);
  }

  function paintHouse(view, left) {
    const { width, centre, overhang, depth: z } = view.design;
    const depth = left ? 5.72 : 6.17;
    const wide = left ? 11.7 : 11.55;
    const inner = centre + (left ? -1 : 1) * width * 0.5;
    const join = view.config.overhangHeight;
    const eave = left ? 7.58 : 7.83;
    const lower = left ? [inner - wide, inner] : [inner, inner + wide];
    const upper = left ? [lower[0], inner + overhang] : [inner - overhang, lower[1]];
    const palette = left
      ? { wall: "#f0d9aa", side: "#c1a87d", shadow: "#a08768", accent: "#508283", tile: 0 }
      : { wall: "#f1c29a", side: "#d29b73", shadow: "#a97259", accent: "#437d81", tile: 2 };
    const back = [upper[0], upper[1]];
    // The upper opening tapers towards the beacon. Its near edge therefore
    // determines the sight line even though the scene has full-depth houses.
    const cut = left ? 1 : 0;
    back[cut] = mix(upper[cut], view.config.beaconX, depth / (view.config.beaconZ - z));
    storey(view, lower, lower, 0, join, z, depth, palette, left, false);
    if (overhang > 0) {
      view.polygon([[upper[0], join, z], [upper[1], join, z], [back[1], join, z + depth],
        [back[0], join, z + depth]], "#99896f");
      const brace = inner + (left ? -0.02 : 0.02);
      for (const shift of [0.17, 2.2, 4.51]) {
        view.line([[brace, join - 0.49, z + shift], [brace + (left ? 0.68 : -0.68), join + 0.012, z + shift]],
          "#765e49", 3.4);
      }
    }
    storey(view, upper, back, join, eave, z, depth, palette, left, true);
    roof(view, upper, back, eave, z, depth, palette, left);
  }

  function storey(view, [a, b], [c, d], bottom, top, z, depth, palette, left, upper) {
    const behind = z + depth;
    const leftEdge = a - (c - a) * z / depth;
    const rightEdge = b - (d - b) * z / depth;
    if (view.x < leftEdge) paintSide(view, a, c, bottom, top, z, depth, palette, false);
    if (view.x > rightEdge) paintSide(view, b, d, bottom, top, z, depth, palette, true);
    front(view, a, bottom, z, b - a, top - bottom, palette.wall);
    front(view, a, top - 0.34, z - 0.014, b - a, 0.34, "rgba(96,62,45,.29)");
    front(view, a, top - 0.071, z - 0.02, b - a, 0.073, "#f7e2b9");
    front(view, a + 0.08, bottom + 0.26, z - 0.012, 0.095, top - bottom - 0.41, "rgba(255,249,214,.43)");
    front(view, b - 0.19, bottom + 0.26, z - 0.012, 0.12, top - bottom - 0.41, "rgba(147,105,72,.24)");
    for (let i = 0; i < 92; i++) {
      const x = a + 0.13 + noise(i * 4 + 38) * (b - a - 0.26);
      const y = bottom + noise(i + 1239) * (top - bottom);
      view.dot(x, y, z - 0.021, 0.013 + 0.055 * noise(i + 19),
        i % 3 ? "rgba(125,88,51,.10)" : "rgba(254,243,199,.55)", 0.42);
    }
    if (!upper) {
      front(view, a, 0, z - 0.022, b - a, 0.26, "#a29c80");
      for (let i = 0; i < 19; i++) {
        const x = mix(a + 0.04, b - 0.41, i / 18);
        front(view, x, 0.038, z - 0.025, 0.37, 0.14 + noise(i) * 0.06,
          i % 3 === 0 ? "#bab193" : "#b0a88c");
      }
      const door = a + (b - a) * (left ? 0.31 : 0.68);
      paintDoor(view, door, z, palette.accent);
      paintWindow(view, a + (b - a) * (left ? 0.73 : 0.31), 1.62, z, 0.99, 1.27, palette, 201);
      flowers(view, left ? b - 0.67 : a + 0.65, 0.11, z - 0.37, 0.58, 0.56, left ? 116 : 583, 36);
      const pot = door + (left ? -1.25 : 1.24);
      lathe(view, pot, z - 0.42, [[0.04, 0.17], [0.31, 0.23], [0.36, 0.235]],
        ["#d09270", "#b0775e", "#935644"]);
      flowers(view, pot, 0.33, z - 0.45, 0.23, 0.62, left ? 419 : 873, 22);
    } else {
      const centres = left ? [0.17, 0.47, 0.8] : [0.19, 0.53, 0.84];
      centres.forEach((centre, index) => {
        paintWindow(view, mix(a, b, centre), bottom + 0.97 + (left ? 0.07 : 0), z,
          index === 1 ? 1.14 : 1.07, left ? 1.63 : 1.88, palette, index * 13 + (left ? 78 : 143));
      });
      front(view, a, bottom + 0.06, z - 0.031, b - a, 0.13, "rgba(162,101,57,.37)");
    }
    view.line([[a, top, z], [c, top, behind]], "#d6c096");
    view.line([[b, top, z], [d, top, behind]], "#d0a480");
  }

  function paintSide(view, a, b, bottom, top, z, depth, palette, shady) {
    const depthPoint = (t, y, outset = 0) => [mix(a, b, t) + outset * (shady ? 1 : -1), y, z + t * depth];
    const sidePatch = (start, end, y0, y1, fill) => {
      view.polygon([depthPoint(start, y0, 0.012), depthPoint(end, y0, 0.012),
        depthPoint(end, y1, 0.012), depthPoint(start, y1, 0.012)], fill);
    };
    sidePatch(0, 1, bottom, top, shady ? palette.side : palette.wall);
    sidePatch(0, 1, top - 0.43, top, "rgba(104,71,56,.25)");
    sidePatch(0.04, 0.18, bottom + 0.03, top - 0.42, "rgba(238,217,183,.20)");
    sidePatch(0.29, 0.6, bottom + 0.9, bottom + 2.66, palette.shadow);
    sidePatch(0.33, 0.57, bottom + 0.99, bottom + 2.54, "#395f62");
    sidePatch(0.355, 0.548, bottom + 1.85, bottom + 2.49, "#739794");
    sidePatch(0.25, 0.65, bottom + 0.83, bottom + 1.0, "#d7c19d");
    sidePatch(0.434, 0.457, bottom + 1.03, bottom + 2.5, "#bfc5ac");
    sidePatch(0.35, 0.55, bottom + 1.71, bottom + 1.79, "#bfc5ac");
    for (let plank = 0; plank < 7; plank++) {
      const v = bottom + 0.09 + plank * 0.14;
      sidePatch(0.04 + noise(plank) * 0.6, 0.89, v, v + 0.016, "rgba(117,95,67,.13)");
    }
  }

  function paintDoor(view, x, z, tone) {
    const left = x - 0.65;
    front(view, left - 0.22, 0.005, z - 0.05, 1.74, 2.5, "#a2886b");
    front(view, left - 0.15, 0.045, z - 0.07, 1.59, 2.43, "#d3c1a0");
    front(view, left, 0.08, z - 0.095, 1.29, 2.27, "#6a8580");
    front(view, left + 0.08, 0.15, z - 0.106, 1.13, 1.55, tone);
    front(view, left + 0.04, 1.71, z - 0.112, 1.21, 0.6, "#355f6b");
    front(view, left + 0.62, 1.7, z - 0.124, 0.052, 0.61, "#b4bca1");
    for (let i = 0; i < 7; i++) front(view, left + i * 0.18 + 0.08, 0.17, z - 0.122, 0.015, 1.48, "#436d70");
    front(view, left - 0.21, 0.012, z - 0.25, 1.72, 0.11, "#b0a68a");
    view.dot(left + 1.06, 0.96, z - 0.136, 0.055, "#ead199");
  }

  function paintWindow(view, x, y, z, width, height, palette, seed) {
    const dark = "#2a5261";
    const a = x - width / 2;
    front(view, a - 0.18, y - 0.10, z - 0.036, width + 0.30, height + 0.23, "#a98e6e");
    front(view, a - 0.12, y - 0.044, z - 0.052, width + 0.23, height + 0.18, "#f2dfb8");
    front(view, a, y, z - 0.068, width, height, dark);
    view.polygon([[a + 0.06, y + height * 0.46, z - 0.075], [a + width - 0.065, y + height * 0.8, z - 0.075],
      [a + width - 0.065, y + height * 0.94, z - 0.075], [a + 0.06, y + height * 0.94, z - 0.075]], "#7da5a3");
    if (seed % 3 !== 0) {
      view.polygon([[a + 0.04, y + height * 0.18, z - 0.079], [a + 0.29, y + height * 0.91, z - 0.079],
        [a + 0.04, y + height * 0.91, z - 0.079]], "#c4c9ad");
      view.polygon([[a + width - 0.04, y + height * 0.20, z - 0.079], [a + width - 0.29, y + height * 0.91, z - 0.079],
        [a + width - 0.04, y + height * 0.91, z - 0.079]], "#b2c1a8");
    }
    front(view, x - 0.025, y + 0.01, z - 0.091, 0.051, height - 0.01, "#dacdaf");
    front(view, a + 0.01, y + height * 0.43, z - 0.091, width - 0.02, 0.058, "#dacdaf");
    for (const offset of [-0.54, width + 0.145]) {
      front(view, a + offset - 0.027, y - 0.034, z - 0.078, 0.44, height + 0.05, "#647362");
      front(view, a + offset, y, z - 0.105, 0.39, height - 0.019, palette.accent);
      for (let slat = 1; slat < 9; slat++) {
        const level = y + slat * height / 9;
        front(view, a + offset + 0.042, level, z - 0.113, 0.309, 0.025, "#7f9b8a");
      }
    }
    front(view, a - 0.21, y - 0.10, z - 0.164, width + 0.42, 0.105, "#fbebc5");
    front(view, a - 0.12, y - 0.25, z - 0.208, width + 0.25, 0.19, "#b87457");
    front(view, a - 0.17, y - 0.12, z - 0.22, width + 0.35, 0.055, "#d89b70");
    flowers(view, x, y - 0.07, z - 0.235, width * 0.59, 0.29, seed, 25);
  }

  const TILES = ["#a85d49", "#bb7253", "#cf875e", "#c17d57", "#d2966e", "#ab644b",
    "#c6845f", "#bf7658", "#db976c", "#c58359", "#b57056", "#d28c63"];

  function roof(view, [a, b], [c, d], eave, z, depth, palette, left) {
    const rise = left ? 2.61 : 2.39;
    const ridge = z + depth * 0.46;
    const top = eave + rise;
    const hip = left ? 0.41 : 0.73;
    const [aRidge, bRidge] = [mix(a, c, 0.46) + hip, mix(b, d, 0.46) - hip];
    const near = z - 0.34;
    const leftEdge = a - 0.34;
    const rightEdge = b + 0.34;
    const point = (u, v) => [mix(mix(leftEdge, rightEdge, u), mix(aRidge, bRidge, u), v),
      mix(eave, top, v), mix(near, ridge, v)];
    view.polygon([[c - 0.24, eave, z + depth + 0.32], [d + 0.24, eave, z + depth + 0.32],
      [bRidge, top, ridge], [aRidge, top, ridge]], "#a56854");
    view.polygon([[leftEdge, eave, near], [c - 0.24, eave, z + depth + 0.32], [aRidge, top, ridge]], "#b57557");
    view.polygon([[rightEdge, eave, near], [d + 0.24, eave, z + depth + 0.32], [bRidge, top, ridge]], "#935543");
    view.polygon([point(0, 0), point(1, 0), point(1, 1), point(0, 1)], "#b46b4f");
    const columns = left ? 32 : 31;
    const rows = 10;
    for (let row = rows - 1; row >= 0; row--) {
      for (let column = -1; column < columns; column++) {
        const u = (column + (row % 2) * 0.5) / columns;
        const u0 = Math.max(0, u);
        const u1 = Math.min(1, u + 1 / columns);
        if (u1 <= u0) continue;
        const v0 = row / rows;
        const v1 = (row + 1.03) / rows;
        const light = Math.floor(noise(row * 41 + column + 441 + palette.tile) * TILES.length);
        view.polygon([point(u0, v0 + 0.007), point(u1, v0), point(u1, v1), point(u0, v1)], TILES[light]);
        view.line([point(u0 + (u1 - u0) * 0.19, v0 + 0.018),
          point(u0 + (u1 - u0) * 0.13, v1 - 0.009)], "rgba(250,208,157,.37)", 0.92);
      }
      view.line([point(0, row / rows), point(1, row / rows)], "rgba(95,52,46,.41)", 0.81);
    }
    front(view, leftEdge, eave - 0.158, near, rightEdge - leftEdge, 0.19, "#815a49");
    front(view, leftEdge, eave - 0.041, near - 0.025, rightEdge - leftEdge, 0.072, "#d99d72");
    view.line([[aRidge, top + 0.061, ridge], [bRidge, top + 0.061, ridge]], "#884e43", 5);
    view.line([[aRidge, top + 0.093, ridge - 0.012], [bRidge, top + 0.093, ridge - 0.012]], "#e6a076", 1.4);
    if (left) {
      block(view, mix(a, b, 0.33), top - 0.54, ridge + 0.34, 0.53, 1.28, 0.47,
        ["#d3b291", "#ac8872", "#e5c6a4"]);
      block(view, mix(a, b, 0.33) - 0.09, top + 0.62, ridge + 0.26, 0.69, 0.16, 0.64,
        ["#c38c6d", "#916454", "#d3a087"]);
    }
  }

  function paintCart(view, x, z) {
    const y = 0.66;
    const width = view.config.cartWidth;
    const a = x - width / 2;
    const b = x + width / 2;
    const behind = z + 1.54;
    flat(view, [[a - 0.32, z - 0.69], [b + 0.81, z - 0.19], [b + 0.93, behind + 0.49],
      [a + 0.45, behind + 0.59]], "rgba(59,63,49,.35)", 0.023);
    const rotation = z / 0.39;
    const wheel = (edge, axle) => {
      const outline = (radius) => Array.from({ length: 16 }, (_, i) => [edge,
        0.46 + Math.cos(TAU * i / 16) * radius, axle + Math.sin(TAU * i / 16) * radius]);
      view.polygon(outline(0.46), "#5a4b3d");
      view.polygon(outline(0.36), "#a98a61");
      view.polygon(outline(0.26), "#6e6854");
      for (let spoke = 0; spoke < 5; spoke++) {
        const angle = rotation + spoke * TAU / 5;
        view.line([[edge, 0.46, axle], [edge, 0.46 + Math.cos(angle) * 0.35, axle + Math.sin(angle) * 0.35]],
          "#cea670", 1.36);
      }
    };
    const side = view.x < x ? a : b;
    const farSide = side === a ? b : a;
    for (const axle of [z + 0.28, behind - 0.26]) wheel(farSide, axle);
    block(view, a + 0.12, y, z, width - 0.24, 0.65, 1.61, ["#b88a60", "#987451", "#bda477"]);
    for (let slat = 0; slat < 4; slat++) {
      const level = y + 0.057 + slat * 0.15;
      front(view, a + 0.15, level, z - 0.014, width - 0.30, 0.035, "#ddab70");
      view.line([[side, level, z], [side, level, behind]], "#775740", 0.94);
    }
    for (const axle of [behind - 0.26, z + 0.28]) wheel(side, axle);
    const top = view.config.cartHeight;
    const bow = (frontZ, ratio) => [mix(a + 0.09, b - 0.09, ratio),
      mix(2.04, top, Math.sin(Math.PI * ratio) * 0.88 + 0.12), frontZ];
    const near = z - 0.079;
    for (let stripe = 0; stripe < 9; stripe++) {
      const s = stripe / 9;
      const t = (stripe + 1) / 9;
      view.polygon([bow(near, s), bow(near, t), bow(behind + 0.05, t), bow(behind + 0.05, s)],
        ["#739d9c", "#bac9ac", "#7aa7a5", "#d0d1af", "#85afab"][stripe % 5]);
      view.line([bow(near, s), bow(behind + 0.05, s)], "rgba(52,96,100,.37)", 0.73);
    }
    const seam = Array.from({ length: 10 }, (_, i) => bow(near, i / 9));
    view.line(seam, "#c8c9a9", 1.9);
    view.polygon([bow(near, 0), ...seam.slice(1, -1), bow(near, 1),
      [x + 0.24, 1.35, near], [x - 0.3, 1.35, near]], "#527c7a");
    view.polygon([[a + 0.13, 1.34, z - 0.15], [a + 0.68, 1.34, z - 0.15],
      [a + 0.62, 2.31, z - 0.15], [a + 0.14, 2.08, z - 0.15]], "#bcd0b5");
    view.polygon([[b - 0.13, 1.34, z - 0.15], [b - 0.61, 1.34, z - 0.15],
      [b - 0.57, 2.37, z - 0.15], [b - 0.14, 2.07, z - 0.15]], "#b2c7b1");
    front(view, x - 0.43, 1.34, near - 0.09, 0.86, 0.34, "#b58a60");
    for (let course = 0; course < 3; course++) {
      front(view, x - 0.40, 1.38 + 0.11 * course, near - 0.103, 0.8, 0.023, "#d8ac7c");
    }
    view.dot(x - 0.34, 1.71, near - 0.12, 0.13, "#c9ac82", 0.68);
    view.dot(x + 0.29, 1.73, near - 0.12, 0.19, "#e3c79a", 0.75);
    for (const side of [a + 0.13, b - 0.13]) {
      view.line([[side, y + 0.62, near], [side, 2.1, near]], "#866745", 2.2);
    }
  }

  function paintForeground(view) {
    const { context: ctx, w, h } = view;
    const kerb = Array.from({ length: 33 }, (_, i) => -84 + i * 5.25);
    view.polygon([[-112, 0.49, 11.7], [112, 0.49, 11.7], [112, 0.9, 11.7],
      [-112, 0.9, 11.7]], "#9a9b7e");
    view.polygon([[-112, 0.89, 11.7], [112, 0.89, 11.7], [112, 0.89, 12.2],
      [-112, 0.89, 12.2]], "#c6c1a1");
    for (const x of kerb) block(view, x, 0, 11.6, 0.76, 1.19, 0.63, ["#b7b294", "#8f977c", "#d0c4a5"]);
    view.polygon([[-109, 1.002, 11.53], [109, 1.002, 11.53], [109, 1.029, 11.53],
      [-109, 1.029, 11.53]], "rgba(160,142,105,.57)");
    for (let i = 0; i < 35; i++) {
      const x = -72 + i * 4.27 + noise(i + 979) * 2.41;
      const z = 10.7 + noise(i + 129) * 1.93;
      flowers(view, x, 0.20, z, 0.63 + noise(i + 46) * 0.35, 0.38 + noise(i + 62) * 0.63, 961 + 23 * i, 16);
    }
    const frame = ctx.createLinearGradient(0, 0, 0, h);
    frame.addColorStop(0, "rgba(23,48,56,.15)");
    frame.addColorStop(0.037, "rgba(23,48,56,0)");
    frame.addColorStop(0.93, "rgba(23,48,56,0)");
    frame.addColorStop(1, "rgba(23,48,56,.21)");
    ctx.fillStyle = frame;
    ctx.fillRect(0, 0, w, h);
  }

  function drawAlley(canvas, config, design, clears) {
    const ctx = canvas.getContext("2d");
    if (!ctx) return;
    const bounds = canvas.getBoundingClientRect();
    const ratio = Math.min(window.devicePixelRatio || 1, 2);
    const width = bounds.width;
    const height = bounds.height;
    canvas.width = Math.round(width * ratio);
    canvas.height = Math.round(height * ratio);
    ctx.setTransform(ratio, 0, 0, ratio, 0, 0);
    const unit = Math.min(height / 7.5, width / 15);
    const ground = height - 21;
    const middle = width / 2;
    const left = middle - design.width * unit / 2;
    const right = middle + design.width * unit / 2;
    const inset = design.overhang * unit;
    const upper = ground - config.overhangHeight * unit;
    const head = ground - 6 * unit;
    const outer = 7.0 * unit;
    paint(ctx, [[middle - outer, ground], [left, ground], [left, upper], [left + inset, upper],
      [left + inset, head], [middle - outer, head]], "#ddc099");
    paint(ctx, [[middle + outer, ground], [right, ground], [right, upper], [right - inset, upper],
      [right - inset, head], [middle + outer, head]], "#dfae88");
    paint(ctx, [[middle - outer, head], [left + inset, head], [left + inset, head - 0.42 * unit],
      [middle - outer + unit * 0.57, head - 0.82 * unit]], "#b87657");
    paint(ctx, [[middle + outer, head], [right - inset, head], [right - inset, head - 0.42 * unit],
      [middle + outer - unit * 0.57, head - 0.82 * unit]], "#b87657");
    for (const side of [-1, 1]) {
      const x = middle + side * (design.width * 0.5 + 2.42) * unit;
      ctx.fillStyle = "#a49e80";
      ctx.fillRect(x - unit * 0.27, upper - unit * 1.43, unit * 0.54, unit * 0.91);
      ctx.fillStyle = "#5b8c89";
      ctx.fillRect(x - unit * 0.20, upper - unit * 1.36, unit * 0.4, unit * 0.76);
    }
    paint(ctx, [[middle - outer, ground], [middle + outer, ground]], "#7e8f81", 1);
    const colour = clears ? "#426d65" : "#a34632";
    const y = ground - 0.40 * unit;
    const leftCart = middle - unit * config.cartWidth / 2;
    const rightCart = middle + unit * config.cartWidth / 2;
    const roofY = ground - unit * config.cartHeight;
    ctx.beginPath();
    ctx.moveTo(leftCart, y);
    ctx.lineTo(leftCart, roofY + 0.57 * unit);
    ctx.quadraticCurveTo(leftCart, roofY, leftCart + 0.65 * unit, roofY);
    ctx.lineTo(rightCart - 0.65 * unit, roofY);
    ctx.quadraticCurveTo(rightCart, roofY, rightCart, roofY + 0.57 * unit);
    ctx.lineTo(rightCart, y);
    ctx.closePath();
    ctx.fillStyle = clears ? "#91ada1" : "#ddad95";
    ctx.fill();
    ctx.lineWidth = 1.35;
    ctx.strokeStyle = colour;
    ctx.stroke();
    for (const x of [leftCart + 0.37 * unit, rightCart - 0.37 * unit]) {
      tint(ctx, x, y + 0.10 * unit, 0.23 * unit, 0.30 * unit, "#565c4c");
    }
    const clearance = unit * (config.cartWidth / 2 + config.cartSide);
    ctx.setLineDash([3, 2]);
    for (const x of [middle - clearance, middle + clearance]) paint(ctx, [[x, y], [x, ground + 14]], colour, 1);
    ctx.setLineDash([]);
    const measurement = ground + 10;
    paint(ctx, [[left, measurement], [right, measurement]], colour, 1);
    for (const x of [left, right]) paint(ctx, [[x, measurement - 3], [x, measurement + 4]], colour, 1);
  }

  function createScene(canvas) {
    return new WindowView(canvas);
  }

  window.HarbourArtwork = { createScene, drawAlley };
})();
