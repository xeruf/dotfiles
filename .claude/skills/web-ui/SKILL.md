---
name: web-ui
description: Baseline for web UI — component kit, theming, dark mode, settings toggles, menus, sheets, dialogs, toasts. Use when setting up a web project's UI, adding or restyling components, or deciding any look-and-feel detail that isn't specific to the product.
---

# Web UI baseline

Spend design effort on what makes the product distinct; everything else comes from an established kit, taken as is.

## Kit

- Svelte: **shadcn-svelte** (bits-ui + Tailwind), set up with its own `init`. React: shadcn/ui, the same system.
- A static page or tiny tool with no framework: no kit — CSS tokens on `:root` plus `prefers-color-scheme`.
- Take the kit's defaults: spacing, radii, typography, focus rings, motion, keyboard handling.
  Use its menus, context menus, sheets/drawers, dialogs, toasts and command palette instead of hand-made ones.
- Adding a component means `add`-ing the kit's, then adjusting the copy in the repo — not writing one from scratch.
- Custom UI only where the product is unique; there, build from the kit's tokens so it still fits.

## Theme

- **Follow the system appearance** (mode-watcher in Svelte, default `system`). No in-app switch by default —
  Apple's HIG advises against app-specific appearance settings, and following the OS is enough almost always.
- Add a switch only for a concrete product reason (e.g. long reading or image work where people want it
  to differ from the OS). Then: a labelled System / Light / Dark choice in settings, `System` as default —
  not an icon that cycles.
- **Dark is black**, as on iOS: pure-black base for OLED, raised surfaces slightly grey so layering stays visible.
  Override the kit's dark tokens (shadcn names shown):

  ```css
  .dark {
    --background: oklch(0 0 0);
    --card: oklch(0.17 0 0);
    --popover: oklch(0.2 0 0);
    --muted: oklch(0.2 0 0);
    --border: oklch(0.27 0 0);
  }
  ```

  No separate "OLED" option.

## Deviating

A product that departs from this records the departure and its reason in its own docs or CLAUDE.md,
so the next session doesn't "fix" it back.
