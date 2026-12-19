local storageGrpc = {
  grpc: {
    client: { address: 'storage:8981' },
    enableCompression: false,
  },
};

local cdcParameterCache = {
  cacheSize: 1000,
  cacheDuration: '60s',
  cacheReplacementPolicy: 'LEAST_RECENTLY_USED',
};

{
  maximumMessageSizeBytes: 2 * 1024 * 1024,
  chunkStorage: storageGrpc,
  chunkMappingStorage: {
    chunkMappingValidating: {
      backend: storageGrpc,
    },
  },
  cdcParameterCache: cdcParameterCache,
  actionCache: {
    completenessChecking: {
      backend: storageGrpc,
      maximumTotalTreeSizeBytes: 64 * 1024 * 1024,
    },
  },
}
