<script>
  // A row of Greek-letter keys. MARMOT draws these properly in figures.
  let { label = "", disabled = false, onpick } = $props();
  const GREEK = [["α", "alpha"], ["β", "beta"], ["γ", "gamma"], ["δ", "delta"], ["κ", "kappa"], ["λ", "lambda"], ["μ", "mu"]];
</script>

<span class="gk-row" role="toolbar" aria-label="Greek letters">
  {#if label}<span class="hint">{label}</span>{/if}
  {#each GREEK as [ch, name]}
    <button type="button" class="gk" aria-label="Type {name}" {disabled}
            onmousedown={(e) => { e.preventDefault(); onpick?.(ch); }}>{ch}</button>
  {/each}
</span>

<style>
  .gk-row { display: inline-flex; align-items: center; gap: 4px; flex-wrap: wrap; }
  .gk-row .hint { margin-right: 6px; }
  .gk { font: inherit; font-size: 15px; width: 34px; height: 32px; border: 1px solid var(--line2); border-radius: 8px;
    background: #fff; color: var(--ink); cursor: pointer; }
  .gk:hover:not(:disabled) { background: var(--teal-tint); }
  .gk:disabled { color: var(--faint); cursor: default; }
</style>
