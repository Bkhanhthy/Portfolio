// A scroll-linked liquid wipe: scrolling down fills the About panel with blue;
// scrolling upward reverses it. No timers or autoplay are needed.
const clamp = (n, min = 0, max = 1) => Math.min(max, Math.max(min, n));

function liquidClip(progress) {
  const p = clamp(progress);
  if (p === 0) return "polygon(0% 0%, 100% 0%, 100% 0%, 0% 0%)";
  if (p === 1) return "polygon(0% 0%, 100% 0%, 100% 100%, 0% 100%)";

  const points = ["0% 0%", "100% 0%"];
  const strength = Math.sin(Math.PI * p);
  for (let i = 72; i >= 0; i--) {
    const x = i / 72;
    // A rounded, descending liquid front with a deeper flowing central tongue.
    const surface = p * 100 + strength * (
      7 * Math.sin(x * Math.PI * 3.2 + p * Math.PI * 2.2) +
      19 * Math.exp(-Math.pow((x - 0.56) / 0.19, 2)) - 3
    );
    points.push(`${(x * 100).toFixed(2)}% ${clamp(surface, 0, 100).toFixed(2)}%`);
  }
  return `polygon(${points.join(", ")})`;
}

function initPour() {
  const track = document.querySelector(".pour-track");
  const frame = document.querySelector(".pour-frame");
  const layer = document.querySelector(".pour-layer");
  const original = document.querySelector(".about-content");
  if (!track || !frame || !layer || !original) return;

  const clone = original.cloneNode(true);
  clone.removeAttribute("id");
  clone.querySelectorAll("[id]").forEach(node => node.removeAttribute("id"));
  layer.replaceChildren(clone);
  document.documentElement.classList.add("has-pour");

  let pending = false;
  function update() {
    pending = false;
    const preferredTop = parseFloat(getComputedStyle(document.documentElement).getPropertyValue("--sticky-top")) || 92;
    const frameHeight = frame.offsetHeight;
    const fitsViewport = frameHeight + preferredTop + 8 <= window.innerHeight;

    track.classList.toggle("is-static", !fitsViewport);
    const rect = track.getBoundingClientRect();
    let progress;
    if (fitsViewport) {
      const distance = track.offsetHeight - frameHeight;
      progress = clamp((preferredTop - rect.top) / Math.max(1, distance));
    } else {
      // Small or short screens use normal scrolling rather than pinning.
      const viewport = window.innerHeight;
      progress = clamp((viewport * .9 - rect.top) / Math.max(1, viewport * .72));
    }
    layer.style.clipPath = liquidClip(progress);
  }

  function requestUpdate() {
    if (!pending) {
      pending = true;
      requestAnimationFrame(update);
    }
  }

  window.addEventListener("scroll", requestUpdate, { passive: true });
  window.addEventListener("resize", requestUpdate);
  if ("ResizeObserver" in window) {
    new ResizeObserver(requestUpdate).observe(frame);
  }
  update();
}

function initReveals() {
  if (!("IntersectionObserver" in window)) return;
  const observer = new IntersectionObserver(entries => {
    for (const entry of entries) {
      if (entry.isIntersecting) {
        entry.target.classList.add("is-visible");
        observer.unobserve(entry.target);
      }
    }
  }, { threshold: 0.04 });

  document.documentElement.classList.add("has-reveals");
  document.querySelectorAll(".reveal").forEach(el => observer.observe(el));
}

if (!window.matchMedia("(prefers-reduced-motion: reduce)").matches) {
  initPour();
  initReveals();
}
