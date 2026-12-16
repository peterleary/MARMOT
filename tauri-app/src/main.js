import { mount } from "svelte";
import App from "./App.svelte";

// An Esc the page leaves alone goes on to the Mac app's window, which then leaves full screen
window.addEventListener("keydown", (e) => { if (e.key === "Escape") e.preventDefault(); });

const app = mount(App, {
  target: document.getElementById("app"),
});

export default app;
