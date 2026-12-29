interface GPUCommandBuffer {
};

interface GPUQueue {
  undefined submit(GPUCommandBuffer commandBuffer);
};

interface GPUBuffer {
  Promise<undefined> mapAsync(
    unsigned long mode,
    unsigned long long offset,
    unsigned long long size
  );
  undefined unmap();
};
