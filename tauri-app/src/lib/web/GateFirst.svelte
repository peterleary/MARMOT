<script>
  // Gate first (beta): the gate helper, over the whole page. It is a page of
  // its own (public/gate/, plain files, with Kestrel's gating code unchanged
  // beside it) shown in a frame. The files to gate are handed to it here in
  // the browser, and the gated ones come back the same way: nothing is
  // uploaded by this step.
  import { onMount } from "svelte";

  // `state`: the gates as they were left, when they are being changed
  let { files, state = null, ondone, oncancel } = $props();

  // The frame's page looks for this on its parent as soon as it loads
  window.marmotGate = { get files() { return files; }, get state() { return state; }, done: (result) => ondone(result), cancel: () => oncancel() };
  onMount(() => () => { delete window.marmotGate; });
</script>

<div class="gate" role="dialog" aria-modal="true" aria-label="Gate first">
  <iframe title="Gate first" src="./gate/index.html"></iframe>
</div>

<style>
  .gate { position: fixed; inset: 0; z-index: 50; background: var(--bg); }
  iframe { width: 100%; height: 100%; border: 0; display: block; }
</style>
