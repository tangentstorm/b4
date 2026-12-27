#!/usr/bin/env node
import { serve, readOptions, USAGE } from './b4ws-server.mjs'

try {
  const { help, ...options } = readOptions(process.argv.slice(2), process.env)
  if (help) console.log(USAGE)
  else {
    const { address, port, family } = (await serve(options)).address() as { address: string, port: number, family: string }
    console.log(`b4ws listening on ws://${family === 'IPv6' ? `[${address}]` : address}:${port}`)
  }
} catch (e: any) {
  console.error(`b4ws: ${e.message}`)
  process.exitCode = 1
}
