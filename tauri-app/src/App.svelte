<script>
  import { invoke } from "./lib/platform.js";
  import { addPending } from "./lib/utils/web-upload.js";
  import { listen } from "./lib/platform.js";
  import { onMount } from "svelte";
  import SplashScreen from "./lib/components/SplashScreen.svelte";
  import WebSetup from "./lib/web/WebSetup.svelte";
  import { metadata } from "./lib/stores/metadata.js";
  import { rscriptPath, rVersion, marmotInstalled, packageStatus, quartoPath, quartoVersion, rChecked } from "./lib/stores/pipeline.js";

  // Drop FCS files (and the sheet) anywhere on the page
  let dragging = $state(false);
  $effect(() => {
    // Only files from the computer; rows dragged within the page are not uploads
    const over = (e) => { if (!Array.from(e.dataTransfer?.types || []).includes("Files")) return; e.preventDefault(); dragging = true; };
    const leave = (e) => { if (!e.relatedTarget) dragging = false; };
    const drop = (e) => {
      e.preventDefault(); dragging = false;
      if (e.marmotHandled) return;   // a drop box on the page took it already
      const files = Array.from(e.dataTransfer?.files || []);
      if (!files.length) return;
      // Dropped files wait in a list on step 1 until "Upload all"
      addPending(files);
    };
    window.addEventListener("dragover", over);
    window.addEventListener("dragleave", leave);
    window.addEventListener("drop", drop);
    // A drag that ends anywhere else (Escape, dropped outside) clears it too
    const end = () => { dragging = false; };
    window.addEventListener("dragend", end);
    return () => {
      window.removeEventListener("dragend", end);
      window.removeEventListener("dragover", over);
      window.removeEventListener("dragleave", leave);
      window.removeEventListener("drop", drop);
    };
  });
  let splashVisible = $state(true);
  let splashFading = $state(false);
  let splashStatus = $state("Starting up...");
  let splashMissing = $state([]);
  let quartoInstalling = $state(false);
  let quartoInstallStatus = $state("");

  function hideSplash() {
    splashFading = true;
    setTimeout(() => { splashVisible = false; }, 400);
  }

  /** Complete startup after R and Quarto are confirmed available. */
  async function finishStartup(rPath) {
    rscriptPath.set(rPath);
    splashStatus = "Checking R environment...";
    // Single Rscript invocation returns R version + MARMOT presence +
    // optional package availability. Previously two separate boots.
    try {
      const [version, installed, status] = await invoke("get_r_status", { rscriptPath: rPath });
      rVersion.set(version);
      marmotInstalled.set(installed);
      packageStatus.set(status);
      rChecked.set(true);
    } catch (e) {
      console.warn("R status check failed:", e);
    }
    hideSplash();
  }

  /** Called from SplashScreen when user clicks Install for Quarto. */
  async function onInstallQuarto() {
    quartoInstalling = true;
    quartoInstallStatus = "Starting install...";

    const unlistenLog = await listen("quarto-install-log", (e) => {
      quartoInstallStatus = e.payload;
    });
    const unlistenDone = await listen("quarto-install-done", async (e) => {
      unlistenLog();
      unlistenDone();
      if (e.payload.success) {
        quartoInstallStatus = "Verifying installation...";
        const qPath = await invoke("find_quarto_cached").catch(() => null);
        if (qPath) {
          quartoPath.set(qPath);
          invoke("get_quarto_info", { quartoPath: qPath })
            .then((ver) => quartoVersion.set(ver))
            .catch(() => {});
          quartoInstalling = false;
          quartoInstallStatus = "";
          splashMissing = splashMissing.filter((d) => d.name !== "Quarto");
          // If no more missing deps, continue startup
          if (splashMissing.length === 0) {
            // rPath was found earlier (Quarto was the only missing dep)
            const rPath = await invoke("find_rscript_cached").catch(() => null);
            if (rPath) await finishStartup(rPath);
          }
        } else {
          quartoInstalling = false;
          quartoInstallStatus = "Installed but not found on PATH. Please restart the app.";
        }
      } else {
        quartoInstalling = false;
        quartoInstallStatus = "Installation failed. Try installing manually.";
      }
    });

    try {
      await invoke("install_quarto");
    } catch (e) {
      unlistenLog();
      unlistenDone();
      quartoInstalling = false;
      // "no_method" means no package manager found — show the manual link
      if (e === "no_method") {
        // Mark as not installable so SplashScreen shows the link instead
        splashMissing = splashMissing.map((d) =>
          d.name === "Quarto" ? { ...d, installable: false } : d
        );
        quartoInstallStatus = "No package manager found.";
      } else {
        quartoInstallStatus = "Error: " + e;
      }
    }
  }

  onMount(async () => {
    splashStatus = "Loading metadata and detecting R & Quarto...";

    // Metadata load + Rscript + Quarto detection in parallel (independent operations).
    // Start with an EMPTY metadata (pipeline settings defaults, no file rows,
    // no marker rows) so the user's first action is to Open an existing Excel
    // or Browse to an FCS folder — the Welcome panel explains both paths.
    const [rPath, , qPath] = await Promise.all([
      invoke("find_rscript_cached").catch(() => null),
      invoke("create_new_metadata")
        .then((d) => metadata.set(d))
        .catch(() => {}),
      invoke("find_quarto_cached").catch(() => null),
    ]);

    // Quarto detection
    if (qPath) {
      quartoPath.set(qPath);
      invoke("get_quarto_info", { quartoPath: qPath })
        .then((ver) => quartoVersion.set(ver))
        .catch(() => {});
    }

    // Block startup if R or Quarto is missing
    const deps = [];
    if (!rPath) {
      deps.push({ name: "R", url: "https://cloud.r-project.org/", description: "Statistical computing environment" });
    }
    if (!qPath) {
      // Quarto is installable only when R is present (R missing = sort that first)
      deps.push({
        name: "Quarto",
        url: "https://quarto.org/docs/get-started/",
        description: "Document rendering engine",
        installable: !!rPath,
      });
    }
    if (deps.length > 0) {
      splashMissing = deps;
      return; // stay on splash screen
    }

    await finishStartup(rPath);
  });
</script>

{#if splashVisible}
  <div class="splash-wrapper" class:fading={splashFading}>
    <SplashScreen
      status={splashStatus}
      missing={splashMissing}
      {onInstallQuarto}
      installingQuarto={quartoInstalling}
      installStatus={quartoInstallStatus}
    />
  </div>
{/if}

{#if dragging}
  <div class="drop-overlay">Drop your FCS files here (and your MARMOT metadata sheet, if you have one)</div>
{/if}

<WebSetup />

<style>
  .drop-overlay {
    position: fixed; inset: 0; z-index: 2000; display: flex; align-items: center; justify-content: center;
    background: rgba(15, 23, 42, 0.55); color: #fff; font-size: 1.3rem; font-weight: 600;
    border: 4px dashed #93c5fd; pointer-events: none;
  }
  .splash-wrapper {
    opacity: 1;
    transition: opacity 0.4s ease;
  }
  .splash-wrapper.fading {
    opacity: 0;
    pointer-events: none;
  }

  :global(*) {
    box-sizing: border-box;
    margin: 0;
    padding: 0;
  }
  :global(body) {
    font-family: -apple-system, BlinkMacSystemFont, "Segoe UI", Roboto,
      "Helvetica Neue", Arial, sans-serif;
    background: #f8fafc;
    color: #333;
    overflow: hidden;
  }
</style>
