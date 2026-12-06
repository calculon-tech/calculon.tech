// Registers <pinball-stage> custom element.
import { PinballStage } from "./stage.mjs";

if (window.customElements && !window.customElements.get("pinball-stage")) {
  window.customElements.define("pinball-stage", PinballStage);
}
