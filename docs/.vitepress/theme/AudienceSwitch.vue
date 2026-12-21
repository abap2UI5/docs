<template>
  <div class="family-switch">
    <button type="button" popovertarget="family-roles">For developers <svg viewBox="0 0 24 24" aria-hidden="true"><path d="M5 9l7 7 7-7"/></svg></button>
    <nav id="family-roles" class="family-panel" popover="auto" aria-label="Switch audience">
      <a href="https://abap2ui5.github.io/" target="_self"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M3 10l9-8 9 8v11h-7v-7h-4v7H3z"/></svg>Home</a>
      <a href="/docs/" target="_self" aria-current="true"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M7 6l-6 6 6 6m10-12 6 6-6 6M14 3l-4 18"/></svg>For developers<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M4 12l5 5L20 6"/></svg></a>
      <a href="https://abap2ui5.github.io/docs-manager/" target="_self"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M3 21V4h12v17M15 10h6v11M1 21h22M7 8h4M7 12h4M7 16h4"/></svg>For managers</a>
      <a href="https://abap2ui5.github.io/docs-insights/" target="_self"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M2 7l10-5 10 5-10 5zM2 12l10 5 10-5M2 17l10 5 10-5"/></svg>For architects</a>
    </nav>
  </div>
</template>
