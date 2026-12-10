// Questions and messages for the web screens: one small box on the page, in
// place of the browser's confirm() and alert(). The desktop app's window has
// neither (there, confirm() answers "no" without asking and alert() shows
// nothing), so the page brings its own, and uses it in the browser too: one
// way of asking, wherever the screens run.

function box(message, withCancel) {
  return new Promise((resolve) => {
    const shade = document.createElement("div");
    shade.setAttribute("role", withCancel ? "alertdialog" : "alert");
    shade.setAttribute("aria-modal", "true");
    shade.style.cssText = "position:fixed;inset:0;z-index:5000;display:flex;align-items:center;justify-content:center;background:rgba(46,36,28,.45);font-family:Inter,system-ui,-apple-system,sans-serif";
    const card = document.createElement("div");
    card.style.cssText = "background:#fff;color:#2E241C;border-radius:12px;padding:22px 24px 18px;max-width:min(520px,90vw);box-shadow:0 12px 40px rgba(0,0,0,.25);font-size:14px;line-height:1.5";
    const text = document.createElement("p");
    text.style.cssText = "margin:0 0 18px;white-space:pre-wrap;overflow-wrap:anywhere";
    text.textContent = String(message);
    const row = document.createElement("div");
    row.style.cssText = "display:flex;justify-content:flex-end;gap:10px";
    const button = (label, primary) => {
      const b = document.createElement("button");
      b.type = "button";
      b.textContent = label;
      b.style.cssText = "font:inherit;font-size:14px;padding:8px 18px;border-radius:8px;cursor:pointer;"
        + (primary ? "border:none;background:#2E7D79;color:#fff" : "border:1px solid #D6CABB;background:#fff;color:#2E241C");
      return b;
    };
    const before = document.activeElement;
    const close = (answer) => {
      document.removeEventListener("keydown", keys, true);
      shade.remove();
      before?.focus?.();
      resolve(answer);
    };
    const keys = (e) => {
      if (e.key === "Escape") { e.preventDefault(); e.stopPropagation(); close(false); }
      else if (e.key === "Enter") { e.preventDefault(); e.stopPropagation(); close(true); }
    };
    const okButton = button("OK", true);
    okButton.onclick = () => close(true);
    if (withCancel) {
      const cancel = button("Cancel", false);
      cancel.onclick = () => close(false);
      row.append(cancel);
    }
    row.append(okButton);
    card.append(text, row);
    shade.append(card);
    document.body.append(shade);
    document.addEventListener("keydown", keys, true);
    okButton.focus();
  });
}

/** Ask a yes-or-no question. Resolves to true for OK. */
export const ask = (message) => box(message, true);

/** Say something the user has to see. Resolves when it is closed. */
export const tell = (message) => box(message, false);
