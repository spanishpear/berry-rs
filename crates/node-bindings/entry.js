// Keep the generated Node-API loader intact. The supported V8 build takes
// the fast path for the normal package entrypoint, not a separate public API.
import { Buffer } from 'node:buffer'
import { createRequire } from 'node:module'
import { parseObject as parseObjectStable } from './index.js'

export { __napiBindingTarget, parse, parseFile, parseSelected } from './index.js'

const require = createRequire(import.meta.url)
const path = './berry-v8.node'
const compatibleV8 =
	process.platform === 'linux' &&
	process.arch === 'x64' &&
	process.version === 'v24.24.0' &&
	process.versions.v8 === '13.6.233.17-node.66'
let parseAscii
if (compatibleV8) {
	// The sidecar is deliberately absent from packages built on other
	// platforms or Node versions. Do not hide a broken installed binary.
	let sidecar
	try {
		sidecar = require.resolve(path)
	} catch (error) {
		if (error.code !== 'MODULE_NOT_FOUND') throw error
	}
	if (sidecar) ({ parseAscii } = require(sidecar))
}

const latin1 = Function.call.bind(Buffer.prototype.toString)
const isBuffer = Buffer.isBuffer

export function parseObject(contents) {
	if (!parseAscii || !isBuffer(contents)) return parseObjectStable(contents)
	// An immutable string is the only native argument. Latin-1 preserves
	// every byte and the sidecar rejects non-ASCII without misparsing it.
	const result = parseAscii(latin1(contents, 'latin1'))
	return result === null ? parseObjectStable(contents) : result
}
