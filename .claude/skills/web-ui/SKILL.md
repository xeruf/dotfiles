---
name: web-ui
description: Baseline for web UI in apps and websites — component kit, colours, dark and black themes, theme settings, menus, sheets, dialogs, toasts, motion. Use when setting up a web project's UI, adding or restyling components, or deciding any look-and-feel detail that isn't specific to the product.
---

# Web UI baseline

Take an established kit as is; spend design effort only where the product is distinct.

## Kit

- Svelte: **shadcn-svelte** (bits-ui + Tailwind), set up with its own `init`. React: shadcn/ui, the same system.
  A static page with no framework: no kit — CSS tokens on `:root` plus `prefers-color-scheme`.
- Take its defaults: spacing, radii, typography, focus rings, motion, keyboard handling.
  Use its menus, context menus, sheets, dialogs, toasts and command palette; a new component is the kit's `add`,
  then adjusted in the repo. Custom UI only where the product is unique, built from the kit's tokens.
- Colours come from a palette, not hand-picked values: the kit's base colour closest to the brand
  (shadcn: neutral, zinc, slate, stone, gray), or for a stronger tint the matching Radix Colors grey
  (slate, mauve, sage, olive, sand). Both ship tested light and dark scales.

## Theme

**Follow the system appearance, with no switch** (mode-watcher in Svelte, default `system`).
Apple's HIG advises against app-specific appearance settings; following the OS is enough almost always.

The dark theme depends on the product:

- **Pages and short-use apps** (landing, marketing, docs, occasional tools): the kit's dark theme as is —
  already off-black with off-white text.
- **Apps used at night or for long stretches** (messaging, feeds, reading, work tools): black is *the* dark theme,
  as on iOS — no Dim/Black choice. Pure-black base; raised surfaces stay grey so layering shows; text softened,
  because full white on black blooms during long reading. Only the base is fixed; the rest are starting points —
  keep the steps between surfaces, adjust to the palette:

  ```css
  .dark {
    --background: oklch(0 0 0);
    --card: oklch(0.17 0 0);
    --popover: oklch(0.2 0 0);
    --muted: oklch(0.2 0 0);
    --border: oklch(0.27 0 0);
    --foreground: oklch(0.93 0 0);
  }
  ```

A switch (System / Light / Dark in settings, default System — never a cycling icon) only with a concrete reason:
- an app people want dark all day regardless of the OS (media, night-shift or monitoring tools);
- a web app people spend long in, since some browsers (notably on Linux) don't pass the system scheme through.

Native apps (Flutter, SwiftUI) follow the same rules with the platform's own theme mode.

## Motion and pages

- Content is visible without animation; motion only enhances. Never hide content until a scroll-reveal fires.
- Honour `prefers-reduced-motion`.
- A landing page's design is product work beyond this baseline; build it from the same kit and tokens
  so the step into the app feels like one product.

## Deviating

A product that departs from this records the departure and its reason in its own docs or CLAUDE.md,
so the next session doesn't "fix" it back.
