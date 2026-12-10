# Another page!

If you delete the markdown file at "~/content/another-page.md", you won't render the "Pages.ALL_" route anymore for this URL.

Instead, you will find yourself on "Pages.ERROR_"!

This is because "ALL_" is only loaded when a markdown file is found matching the current URL. Whereas "ERROR_" is resolved when no markdown file is found at all.

If you want some of your app's routes to be defined from markdown files, I suppose you could treat ERROR_ as the root of the rest of your webapp, and do manual URL path matching to determine which views to load for any URL that isn't backed by a markdown file... I never thought to do that before! 🤯

Anyway, this goes back to [the homepage](/)