<script>
  // A little marmot along the bottom of the run screen. While the pipeline
  // runs it wanders up and down, stopping to burrow, think or eat; it cheers
  // when the run finishes and despairs when it fails, wherever it is. Purely decorative: the
  // status text says the same in words. With reduced motion, the marmot
  // stands still (the first frame of each GIF) and doesn't travel.
  let { phase = "idle" } = $props();   // the pipeline state

  const STAY = ["burrow", "think", "eat"];
  const src = (name) => `./marmots/${name}.gif`;

  // Load them all up front, so a switch never shows an empty gap
  for (const n of ["run", ...STAY, "success", "fail"]) { const im = new Image(); im.src = src(n); }

  // While running, the marmot wanders: it runs to a spot (sometimes right to
  // an edge, sometimes at a sprint), then stops and
  // burrows, thinks or eats where it is, then off again. Where it is, which
  // way it faces and how long the trip takes go to CSS, which moves it.
  let width = $state(0);                 // the strip's width
  let size = $derived(width && width < 600 ? 64 : 128);
  let x = $state(0);                     // left edge, px
  let face = $state(1);                  // 1 faces right (as the GIF), -1 left
  let trip = $state(0);                  // seconds for the current run
  let doing = $state("run");
  const rnd = (a, b) => a + Math.random() * (b - a);
  const pick = (l) => l[Math.floor(Math.random() * l.length)];

  $effect(() => {
    if (phase !== "running" || still || !width) return;
    let t;
    const next = () => {
      const max = Math.max(0, width - size);
      x = Math.min(x, max);
      if (doing !== "run" || Math.random() < 0.35) {
        // off it goes: often to an edge, otherwise somewhere at least a body length away
        let to = Math.random() < 0.35 ? (x > max / 2 ? 0 : max) : rnd(0, max);
        if (Math.abs(to - x) < size) to = x > max / 2 ? rnd(0, Math.max(0, x - size)) : rnd(Math.min(max, x + size), max);
        const dir = Math.sign(to - x) || 1;
        face = dir;                                         // always faces the way it runs
        const speed = Math.random() < 0.2 ? 260 : 120;      // px a second; sometimes a sprint
        trip = Math.abs(to - x) / speed;
        doing = "run";
        x = to;
        t = setTimeout(next, trip * 1000 + 50);
      } else {
        trip = 0;
        doing = pick(STAY);
        t = setTimeout(next, rnd(2500, 6500));
      }
    };
    doing = "run"; trip = 0;
    t = setTimeout(next, 300);
    return () => clearTimeout(t);
  });
  let name = $derived(phase === "running" ? (still ? "run" : doing) : phase === "done" ? "success" : phase === "error" ? "fail" : null);

  // Reduced motion: follow the setting, also if it changes while open
  let still = $state(typeof window !== "undefined" && window.matchMedia?.("(prefers-reduced-motion: reduce)").matches);
  $effect(() => {
    const mq = window.matchMedia?.("(prefers-reduced-motion: reduce)");
    if (!mq) return;
    const on = () => (still = mq.matches);
    mq.addEventListener("change", on);
    return () => mq.removeEventListener("change", on);
  });

  // The still picture: the GIF's first frame, drawn once into a canvas
  let canvas = $state(null);
  $effect(() => {
    if (!still || !name || !canvas) return;
    const im = new Image();
    im.onload = () => {
      const ctx = canvas.getContext("2d");
      ctx.clearRect(0, 0, canvas.width, canvas.height);
      ctx.drawImage(im, 0, 0);
    };
    im.src = src(name);
  });
</script>

{#if name}
  <div class="strip" aria-hidden="true" bind:clientWidth={width}>
    <div class="walker" class:still style:left={still ? "50%" : `${x}px`} style:transition-duration={`${trip}s`}
         style:transform={still ? "translateX(-50%)" : `scaleX(${face})`} style:width={`${size}px`}>
      {#if still}
        <canvas bind:this={canvas} width="128" height="80"></canvas>
      {:else}
        {#key name}<img src={src(name)} alt="" width="128" height="80">{/key}
      {/if}
    </div>
  </div>
{/if}

<style>
  .strip { position: relative; height: 84px; margin-top: 8px; overflow: hidden;
    border-bottom: 2px dashed var(--line2); }
  .walker { position: absolute; bottom: 0; transition-property: left; transition-timing-function: linear; }
  .walker img, .walker canvas { display: block; width: 100%; height: auto; image-rendering: pixelated; }
  @media (max-width: 600px) { .strip { height: 44px; } }
  @media (prefers-reduced-motion: reduce) { .walker { transition: none; } }
</style>
