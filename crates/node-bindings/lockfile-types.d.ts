/** Scalars are strings, like Yarn's SYML parser. */
export interface LockfileMetadata {
	version: string
	cacheKey?: string
}

type LockfileFlag = 'true' | 'false'
type LockfileMap = Record<string, string>

export interface LockfilePackage {
	version?: string
	resolution?: string
	checksum?: string
	integrity?: string
	conditions?: string
	languageName?: string
	linkType?: 'hard' | 'soft'
	dependencies?: LockfileMap
	peerDependencies?: LockfileMap
	bin?: LockfileMap
	dependenciesMeta?: Record<string, { built?: LockfileFlag; optional?: LockfileFlag; unplugged?: LockfileFlag }>
	peerDependenciesMeta?: Record<string, { optional: LockfileFlag }>
}

export type LockfileObject = Record<string, LockfilePackage | LockfileMetadata> & {
	__metadata: LockfileMetadata
}
