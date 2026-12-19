local topology = import 'topology.libsonnet';

local localStore(dir, klmBytes, blocksBytes) = {
  'local': {
    keyLocationMap: {
      onBlockDevice: {
        file: {
          path: dir + '/key_location_map',
          sizeBytes: klmBytes,
        },
      },
      maximumGetAttempts: 16,
      maximumPutAttempts: 64,
    },
    oldBlocks: 8,
    currentBlocks: 24,
    newBlocks: 1,
    blocksOnBlockDevice: {
      source: {
        file: {
          path: dir + '/blocks',
          sizeBytes: blocksBytes,
        },
      },
      spareBlocks: 3,
    },
    persistent: {
      stateDirectoryPath: dir + '/persistent_state',
      minimumEpochInterval: '300s',
    },
  },
};

{
  grpcServers: [{
    listenAddresses: [':8981'],
    authenticationPolicy: { allow: {} },
  }],
  maximumMessageSizeBytes: topology.maximumMessageSizeBytes,
  contentAddressableStorageServer: {
    contentAddressableStorage: {
      chunkStorage: localStore('/storage-cs', 16 * 1024 * 1024, 1024 * 1024 * 1024) + {
        'local'+: {
          newBlocks: 3,
          chunkingParameters: {
            minChunkSizeBytes: 256 * 1024,
            horizonSizeBytes: 8 * 256 * 1024,
          },
        },
      },
      chunkMappingStorage: localStore('/storage-cms', 1024 * 1024, 16 * 1024 * 1024),
    },
    getAuthorizer: { allow: {} },
    putAuthorizer: { allow: {} },
    findMissingAuthorizer: { allow: {} },
    maximumChunkCount: 100000,
  },
  actionCache: {
    backend: localStore('/storage-ac', 1024 * 1024, 16 * 1024 * 1024),
    getAuthorizer: { allow: {} },
    putAuthorizer: { allow: {} },
  },
}
