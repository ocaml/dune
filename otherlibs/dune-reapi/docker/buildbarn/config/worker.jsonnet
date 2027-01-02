local topology = import 'topology.libsonnet';

{
  blobstore: {
    actionCache: topology.actionCache,
    contentAddressableStorage: {
      chunkStorage: topology.chunkStorage,
      chunkMappingStorage: topology.chunkMappingStorage,
      cdcParameterCache: topology.cdcParameterCache,
    },
  },
  maximumMessageSizeBytes: topology.maximumMessageSizeBytes,
  scheduler: { address: 'scheduler:8983' },
  buildDirectories: [{
    native: {
      buildDirectoryPath: '/worker/build',
      cacheDirectoryPath: '/worker/cache',
      maximumCacheFileCount: 10000,
      maximumCacheSizeBytes: 512 * 1024 * 1024,
      cacheReplacementPolicy: 'LEAST_RECENTLY_USED',
    },
    runners: [{
      endpoint: { address: 'unix:///worker/runner' },
      concurrency: 4,
      instanceNamePrefix: '',
      platform: {
        properties: [],
      },
      workerId: {
        hostname: 'dune-reapi-local-worker',
      },
    }],
  }],
  inputDownloadConcurrency: 8,
  outputUploadConcurrency: 8,
  directoryCache: {
    maximumCount: 1000,
    maximumSizeBytes: 1000 * 1024,
    cacheReplacementPolicy: 'LEAST_RECENTLY_USED',
  },
}
