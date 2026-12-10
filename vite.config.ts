import { defineConfig } from "vite"
import elm from 'vite-plugin-elm-watch'
import elmLand from 'elm-land/vite'

export default defineConfig({
  plugins: [
    elm(),
    elmLand({
      router: 'markdown',
      output: 'mpa'
    })
  ]
})
