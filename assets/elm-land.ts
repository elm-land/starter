import './style.css'
import ElmLand from 'elm-land/client'
import Main from '../src/Main.elm'

// 1. Define Elm flags
let flags = {
  env: import.meta.env.MODE,
}

// 2. Start the Elm application
let app : Elm.App<Ports> = ElmLand.init({
  root: Main,
  flags
})

// 3. Handle ports
type Ports = {}