"use strict";

(() => {
  const rideLength = 8;
  const referenceTime = 4;
  const scene = {
    referenceTime, trainSpeed: 6, beaconX: 12, beaconY: 6, beaconZ: 60,
    cartWidth: 3, cartHeight: 3, cartSide: 0.25, overhangHeight: 4
  };
  const designs = [
    { depth: 20, centre: 4, width: 4, overhang: 0 },
    { depth: 40, centre: 4, width: 4, overhang: 0 },
    { depth: 40, centre: 8, width: 2, overhang: 0 },
    { depth: 40, centre: 8, width: 4, overhang: 1 }
  ];
  const japanese = document.documentElement.lang === "ja";
  const words = japanese ? {
    start: "列車を走らせる",
    pause: "列車を止める",
    replay: "もう一度走らせる",
    resume: "ここから走らせる",
    seconds: "秒",
    fits: "通れる",
    blocked: "通れない",
    copied: "コードをコピーしました。",
    selected: "コードを選択しました。",
    note: [
      "発車から3.5〜4.5秒に灯台の灯が見えます。路地は幅4 mで、荷車が通れます。",
      "家並みを20 m海側へ移すと、灯が見えるのは1〜3秒。路地の幅は4 mのままです。",
      "路地を横に4 m移し、幅を2 mにすると灯が見える時刻が戻ります。荷車には3.5 m必要です。",
      "一階の道幅を4 mに戻し、二階を左右から1 mずつ張り出します。灯が見える時刻と、荷車の通り道がそろいます。"
    ],
    view: [
      "線路から20 mに建つ二軒。花の咲く路地の奥に灯台があります。",
      "二軒が線路から40 mのところへ移りました。路地の中心を動かさず、灯が見える時刻が早まります。",
      "家並みは線路から40 m。路地が横に4 m移り、二軒の隙間は2 mです。荷車は手前で止まります。",
      "家並みは線路から40 m。二階が路地の上に張り出し、荷車は広げた一階の間を通ります。"
    ],
    section: (design, fits) =>
      "路地の断面。一階の幅" + design.width + " m、二階の隙間" + (design.width - 2 * design.overhang) +
      " m。荷車は" + (fits ? "通れます。" : "通れません。")
  } : {
    start: "Start the train",
    pause: "Pause train",
    replay: "Replay train",
    resume: "Resume train",
    seconds: "s",
    fits: "Can pass",
    blocked: "Blocked",
    copied: "Code copied.",
    selected: "Code selected.",
    note: [
      "The beacon comes into view from 3.5 to 4.5 seconds after departure. The 4 m alley leaves room for the cart.",
      "Move the houses 20 m toward the sea and the beacon appears earlier, from 1 to 3 seconds. The cart still has a 4 m alley.",
      "Shift the alley 4 m sideways and narrow it to 2 m to recover the original view. The cart needs 3.5 m of clearance.",
      "Widen the street to 4 m and let each upper floor project by 1 m. The beacon appears at the original time and the cart can pass below."
    ],
    view: [
      "The train looks past two houses 20 metres from the track. A lighthouse stands beyond the flower-lined alley.",
      "The houses are 40 metres from the track. The alley stays on the same centreline and the beacon appears earlier.",
      "The houses are 40 metres from the track. The alley shifts 4 metres sideways and narrows to 2 metres. The cart stops in front.",
      "The houses are 40 metres from the track. The top storeys overhang the alley and the cart passes below."
    ],
    section: (design, fits) =>
      "Alley cross section. " + design.width + " m at street level and " +
      (design.width - 2 * design.overhang) + " m between the upper floors. The cart " +
      (fits ? "can pass." : "is blocked.")
  };

  function observe(design) {
    // x at the near face is an interpolation from the moving eye to the beacon.
    // Solve each edge of the opening for time, in seconds after departure.
    const fraction = design.depth / scene.beaconZ;
    const half = design.width / 2 - design.overhang;
    const crossing = (edge) => referenceTime +
      (edge - scene.beaconX * fraction) / (scene.trainSpeed * (1 - fraction));
    return {
      first: crossing(design.centre - half),
      last: crossing(design.centre + half),
      fits: design.width >= scene.cartWidth + 2 * scene.cartSide
    };
  }

  function renderMeasure(node, value, unit) {
    const suffix = document.createElement("span");
    suffix.textContent = unit;
    node.replaceChildren(value + " ", suffix);
  }

  const canvas = document.querySelector("#harbour");
  const cut = document.querySelector("#alley");
  const time = document.querySelector("#time");
  const clock = document.querySelector("#clock");
  const play = document.querySelector("#play");
  const playLabel = document.querySelector("#play-label");
  const designField = document.querySelector("#designs");
  const revealBand = document.querySelector("#reveal-band");
  const revealReading = document.querySelector("#reveal-reading");
  const widthReading = document.querySelector("#width-reading");
  const cartReading = document.querySelector("#cart-reading");
  const note = document.querySelector("#design-note");
  const announcement = document.querySelector("#design-announcement");
  const art = window.HarbourArtwork.createScene(canvas);

  let designIndex = 0;
  let observation = observe(designs[designIndex]);
  let playhead = referenceTime;
  let frame = null;
  let positioned = false;
  let baseTime = 0;
  let baseFrame = 0;
  let lastFrame = 0;

  function draw() {
    const value = playhead.toFixed(2);
    time.value = value;
    time.setAttribute("aria-valuetext", value + " " + words.seconds);
    clock.value = value;
    const visible = playhead > observation.first && playhead < observation.last;
    art.render(scene, designs[designIndex], playhead, visible, observation.fits);
  }

  function drawCrossSection() {
    window.HarbourArtwork.drawAlley(cut, scene, designs[designIndex], observation.fits);
  }

  function updateDesign(announce) {
    const design = designs[designIndex];
    observation = observe(design);
    const range = observation.first.toFixed(2) + "–" + observation.last.toFixed(2);
    revealBand.style.left = observation.first / rideLength * 100 + "%";
    revealBand.style.width = (observation.last - observation.first) / rideLength * 100 + "%";
    renderMeasure(revealReading, range, words.seconds);
    renderMeasure(widthReading, String(design.width), "m");
    cartReading.textContent = observation.fits ? words.fits : words.blocked;
    cartReading.classList.toggle("blocked", !observation.fits);
    note.textContent = words.note[designIndex];
    canvas.setAttribute("aria-label", words.view[designIndex]);
    cut.setAttribute("aria-label", words.section(design, observation.fits));
    if (announce) announcement.textContent = words.note[designIndex];
    drawCrossSection();
    draw();
  }

  function syncButton() {
    play.classList.toggle("is-playing", frame !== null);
    if (frame !== null) {
      playLabel.textContent = words.pause;
    } else if (!positioned) {
      playLabel.textContent = words.start;
    } else {
      playLabel.textContent = playhead >= rideLength ? words.replay : words.resume;
    }
  }

  function stop() {
    if (frame !== null) cancelAnimationFrame(frame);
    frame = null;
    syncButton();
  }

  function advance(now) {
    const elapsed = (now - baseFrame) / 1000;
    playhead = Math.min(rideLength, baseTime + elapsed);
    if (now - lastFrame >= 28 || playhead === rideLength) {
      draw();
      lastFrame = now;
    }
    if (playhead === rideLength) {
      stop();
    } else {
      frame = requestAnimationFrame(advance);
    }
  }

  clock.setAttribute("aria-live", "off");
  if (!art.context) canvas.style.visibility = "hidden";
  time.disabled = false;
  play.disabled = false;
  designField.disabled = false;
  play.addEventListener("click", () => {
    if (frame !== null) {
      stop();
      return;
    }
    if (!positioned || playhead >= rideLength) playhead = 0;
    positioned = true;
    baseTime = playhead;
    baseFrame = performance.now();
    lastFrame = 0;
    frame = requestAnimationFrame(advance);
    syncButton();
  });
  time.addEventListener("input", () => {
    playhead = Number(time.value);
    positioned = true;
    stop();
    draw();
  });
  designField.addEventListener("change", (event) => {
    designIndex = Number(event.target.value);
    updateDesign(true);
  });
  document.addEventListener("visibilitychange", () => {
    if (document.hidden) stop();
  });
  window.addEventListener("resize", () => {
    draw();
    drawCrossSection();
  });
  updateDesign(false);

  const copy = document.querySelector("#copy-code");
  const code = document.querySelector("#example-code");
  const copyStatus = document.querySelector("#copy-status");
  const copyLabel = copy.textContent;
  let copyReset;
  copy.hidden = false;
  copy.addEventListener("click", async () => {
    try {
      await navigator.clipboard.writeText(code.textContent + "\n");
      copyStatus.textContent = words.copied;
      copy.textContent = japanese ? "コピー済み" : "Copied";
      clearTimeout(copyReset);
      copyReset = window.setTimeout(() => { copy.textContent = copyLabel; }, 1700);
    } catch {
      const range = document.createRange();
      range.selectNodeContents(code);
      const selection = window.getSelection();
      selection.removeAllRanges();
      selection.addRange(range);
      copyStatus.textContent = words.selected;
    }
  });
})();
