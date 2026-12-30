// The Vue part of the page: a wrapped OpenBridge button with a slot.
import { h } from "vue";
import ObcButton from "@oicl/openbridge-webcomponents-vue/components/button/ObcButton.vue.js";

export const App = {
  render: () => h(ObcButton, { variant: "raised" }, { default: () => "Start" }),
};
