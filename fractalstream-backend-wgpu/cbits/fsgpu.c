/* The desktop's GPU, for the GPU backends (fractalstream-backend-wgsl,
 * through Backend.WGPU): wgpu-native's webgpu.h, behind a few synchronous
 * calls, as js/gpu.mjs (fractalstream-backend-wasm) is the web's.
 *
 * WebGPU's waits are callbacks; each call here waits for its own, so it
 * returns when the work's done. Calls take turns with one lock (an error
 * scope is the device's, so two threads' work would see each other's
 * errors), but a block's run doesn't hold it while the GPU draws: each
 * block costs a round trip to the GPU, so the render threads' blocks are
 * in flight together. Nor does a compile, while the driver works on it
 * (half a second, for a big shader, on an M5): see fsgpu_compile. And a block waits by polling without blocking,
 * napping 50 us between polls: wgpu's blocking poll took about 1.2 ms
 * more a block (on an M5: 1.45 ms a 64x64 block, against 0.24 ms, and
 * 0.07 ms with blocks from several threads at once).
 *
 * Errors come back as strings the caller frees (fsgpu_free_string).
 *
 * wgpu is Rust: a panic in it (a bug, say, in compiling an unusual
 * shader) can't unwind through C, so it aborts the whole process. So
 * Backend.WGPU has each new shader read and checked in a child process
 * first (this program again, with FRACTALSTREAM_GPU_PROBE=1: see
 * probe_server, at the end), and only once that one survives compiles it
 * here.
 * Every kernel has the bindings Backend.WGSL.Runtime declares: the
 * parameters (a uniform), the arguments (read-only storage), the pixels
 * (storage, a u32 each, 0xIIBBGGRR), the tables (read-only storage), the
 * autocolor palette (read-only storage), and the points to add to it
 * (storage): see Backend.WGSL.Device's GpuAutocolor.
 */
#if !defined(_WIN32)
/* (nanosleep: POSIX, which -std=c11 leaves out on Linux) */
#define _POSIX_C_SOURCE 200809L
#endif
#include <stdatomic.h>
#if defined(_WIN32)
#include <fcntl.h>
#include <io.h>
#endif
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "webgpu/webgpu.h"
#include "webgpu/wgpu.h"

/* The lock, and a nap between polls: POSIX's, or Windows'. (Windows can't
 * sleep for 50 us, so a block's wait there yields the rest of its time
 * slice instead.) */
#if defined(_WIN32)
#include <windows.h>
static SRWLOCK lock = SRWLOCK_INIT;
static void take_lock(void) { AcquireSRWLockExclusive(&lock); }
static void give_lock(void) { ReleaseSRWLockExclusive(&lock); }
static void nap(void) { SwitchToThread(); }
#else
#include <pthread.h>
#include <time.h>
static pthread_mutex_t lock = PTHREAD_MUTEX_INITIALIZER;
static void take_lock(void) { pthread_mutex_lock(&lock); }
static void give_lock(void) { pthread_mutex_unlock(&lock); }
static void nap(void) { nanosleep(&(struct timespec){ 0, 50000 }, NULL); }
#endif
static WGPUInstance instance;
static WGPUAdapter adapter;
static WGPUDevice device;
static WGPUQueue queue;
static WGPUBindGroupLayout layout;
static WGPUPipelineLayout pipeline_layout;
static WGPUBuffer no_tables;
static WGPUBuffer no_palette;   /* for a kernel without autocolor */
static WGPUBuffer no_misses;
static uint64_t max_binding;
static int has_f64;              /* whether shaders can have f64s */
static char *lost;               /* why the device was lost, once it was */

static char *copy_view(const char *prefix, WGPUStringView v) {
  size_t n = v.data ? (v.length == WGPU_STRLEN ? strlen(v.data) : v.length) : 0;
  size_t p = strlen(prefix);
  char *s = malloc(p + n + 1);
  memcpy(s, prefix, p);
  if (n) memcpy(s + p, v.data, n);
  s[p + n] = 0;
  return s;
}

static char *copy_string(const char *s) {
  size_t n = strlen(s) + 1;
  char *c = malloc(n);
  memcpy(c, s, n);
  return c;
}

void fsgpu_free_string(char *s) { free(s); }

/* ---- waiting on callbacks ---- */

struct waited { atomic_int done; int ok; char *message; void *handle; };

/* (for what wgpu answers without the GPU: an adapter, a device, an error
 * scope; it never blocks on the GPU's work) */
static void wait_for(struct waited *w) {
  while (!atomic_load(&w->done)) {
    wgpuInstanceProcessEvents(instance);
    if (!atomic_load(&w->done) && device) wgpuDevicePoll(device, 0, NULL);
  }
}

static void on_adapter(WGPURequestAdapterStatus status, WGPUAdapter a, WGPUStringView message, void *u1, void *u2) {
  (void)u2;
  struct waited *w = u1;
  w->ok = status == WGPURequestAdapterStatus_Success;
  w->handle = a;
  if (!w->ok) w->message = copy_view("No GPU adapter: ", message);
  atomic_store(&w->done, 1);
}

static void on_device(WGPURequestDeviceStatus status, WGPUDevice d, WGPUStringView message, void *u1, void *u2) {
  (void)u2;
  struct waited *w = u1;
  w->ok = status == WGPURequestDeviceStatus_Success;
  w->handle = d;
  if (!w->ok) w->message = copy_view("No GPU device: ", message);
  atomic_store(&w->done, 1);
}

static void on_lost(WGPUDevice const *d, WGPUDeviceLostReason reason, WGPUStringView message, void *u1, void *u2) {
  (void)d; (void)u1; (void)u2;
  if (reason == WGPUDeviceLostReason_Destroyed || reason == WGPUDeviceLostReason_CallbackCancelled) return;
  if (!lost) lost = copy_view("The GPU was lost: ", message);
}

static void on_uncaptured(WGPUDevice const *d, WGPUErrorType type, WGPUStringView message, void *u1, void *u2) {
  (void)d; (void)type; (void)u1; (void)u2;
  /* (every call's work is in error scopes; this is only for what escapes them) */
  fprintf(stderr, "GPU error: %.*s\n", (int)(message.length == WGPU_STRLEN ? strlen(message.data) : message.length), message.data);
}

static void on_scope(WGPUPopErrorScopeStatus status, WGPUErrorType type, WGPUStringView message, void *u1, void *u2) {
  (void)u2;
  struct waited *w = u1;
  w->ok = status == WGPUPopErrorScopeStatus_Success && type == WGPUErrorType_NoError;
  if (!w->ok) {
    const char *what = type == WGPUErrorType_OutOfMemory ? "out of GPU memory: " : "";
    w->message = status == WGPUPopErrorScopeStatus_Success ? copy_view(what, message)
                                                           : copy_string("the GPU's errors couldn't be read");
  }
  atomic_store(&w->done, 1);
}

static void on_map(WGPUMapAsyncStatus status, WGPUStringView message, void *u1, void *u2) {
  (void)u2;
  struct waited *w = u1;
  w->ok = status == WGPUMapAsyncStatus_Success;
  if (!w->ok) w->message = copy_view("the GPU's results couldn't be read: ", message);
  atomic_store(&w->done, 1);
}

/* Work in error scopes: begin, then end with NULL or the first error. */
static void scopes_begin(void) {
  wgpuDevicePushErrorScope(device, WGPUErrorFilter_Validation);
  wgpuDevicePushErrorScope(device, WGPUErrorFilter_OutOfMemory);
}

static char *scopes_end(void) {
  char *first = NULL;
  for (int k = 0; k < 2; k++) {   /* (wgpu has no Internal filter) */
    struct waited w = {0};
    WGPUPopErrorScopeCallbackInfo cb = WGPU_POP_ERROR_SCOPE_CALLBACK_INFO_INIT;
    cb.mode = WGPUCallbackMode_AllowProcessEvents;
    cb.callback = on_scope;
    cb.userdata1 = &w;
    wgpuDevicePopErrorScope(device, cb);
    wait_for(&w);
    if (!w.ok && !first) first = w.message; else free(w.message);
  }
  return first;
}

static WGPUBuffer make_buffer(uint64_t size, WGPUBufferUsage usage) {
  WGPUBufferDescriptor d = WGPU_BUFFER_DESCRIPTOR_INIT;
  d.size = size < 16 ? 16 : (size + 3) / 4 * 4;
  d.usage = usage;
  return wgpuDeviceCreateBuffer(device, &d);
}

/* The instance. On Windows, Direct3D 12 compiles shaders with DXC
 * (dxcompiler.dll, beside the program: dev-tools/wgpu/fetch.sh fetches
 * it), where it's there: only with DXC does wgpu give shaders doubles
 * (SHADER_F64). Without it, wgpu's default (FXC). */
static void on_log(WGPULogLevel level, WGPUStringView message, void *u) {
  (void)level; (void)u;
  fprintf(stderr, "wgpu: %.*s\n", (int)(message.length == WGPU_STRLEN ? strlen(message.data) : message.length), message.data);
}

static WGPUInstance make_instance(void) {
  /* (FS_WGPU_LOG=1: wgpu's own log, on stderr, for finding out why) */
  const char *log = getenv("FS_WGPU_LOG");
  if (log && *log) {
    wgpuSetLogCallback(on_log, NULL);
    wgpuSetLogLevel(WGPULogLevel_Info);
  }
#if defined(_WIN32)
  static char path[MAX_PATH + 32];
  DWORD n = GetModuleFileNameA(NULL, path, MAX_PATH);
  char *slash = n ? strrchr(path, '\\') : NULL;
  if (slash) {
    strcpy(slash + 1, "dxcompiler.dll");
    int found = GetFileAttributesA(path) != INVALID_FILE_ATTRIBUTES;
    if (log && *log) fprintf(stderr, "fsgpu: %s %s\n", path, found ? "is there: using DXC" : "isn't there: using FXC");
    if (found) {
      WGPUInstanceExtras extras;
      memset(&extras, 0, sizeof extras);
      extras.chain.sType = (WGPUSType)WGPUSType_InstanceExtras;
      extras.dx12ShaderCompiler = WGPUDx12Compiler_Dxc;
      extras.dxcPath = (WGPUStringView){ path, WGPU_STRLEN };
      extras.dxcMaxShaderModel = WGPUDxcMaxShaderModel_V6_0;
      WGPUInstanceDescriptor d = WGPU_INSTANCE_DESCRIPTOR_INIT;
      d.nextInChain = &extras.chain;
      WGPUInstance i = wgpuCreateInstance(&d);
      if (i) return i;
    }
  }
#endif
  return wgpuCreateInstance(NULL);
}

/* ---- the calls ---- */

/* Start the GPU: NULL, or why there's none. Once; later calls give the
 * first's answer. */
static char *init_error;
static int initialized;

char *fsgpu_init(void) {
  take_lock();
  if (initialized) {
    char *e = init_error ? copy_string(init_error) : NULL;
    give_lock();
    return e;
  }
  initialized = 1;
  instance = make_instance();
  if (!instance) { init_error = copy_string("No WebGPU here (wgpu couldn't start)"); goto done; }

  struct waited wa = {0};
  WGPURequestAdapterOptions opts = WGPU_REQUEST_ADAPTER_OPTIONS_INIT;
  opts.powerPreference = WGPUPowerPreference_HighPerformance;
  WGPURequestAdapterCallbackInfo acb = WGPU_REQUEST_ADAPTER_CALLBACK_INFO_INIT;
  acb.mode = WGPUCallbackMode_AllowProcessEvents;
  acb.callback = on_adapter;
  acb.userdata1 = &wa;
  wgpuInstanceRequestAdapter(instance, &opts, acb);
  wait_for(&wa);
  if (!wa.ok || !wa.handle) { init_error = wa.message ? wa.message : copy_string("No GPU adapter"); goto done; }
  adapter = wa.handle;

  /* (as large a storage buffer as the GPU allows, for tables) */
  WGPULimits supported = WGPU_LIMITS_INIT;
  wgpuAdapterGetLimits(adapter, &supported);
  WGPULimits required = WGPU_LIMITS_INIT;
  required.maxStorageBufferBindingSize = supported.maxStorageBufferBindingSize;
  required.maxBufferSize = supported.maxBufferSize;
  max_binding = supported.maxStorageBufferBindingSize;

  /* (doubles, where the GPU has them, for the GPU f64 backend: wgpu has
   * them on Vulkan and DirectX 12, not Metal) */
  WGPUFeatureName f64 = (WGPUFeatureName)WGPUNativeFeature_ShaderF64;
  has_f64 = wgpuAdapterHasFeature(adapter, f64);

  struct waited wd = {0};
  WGPUDeviceDescriptor dd = WGPU_DEVICE_DESCRIPTOR_INIT;
  dd.requiredLimits = &required;
  if (has_f64) { dd.requiredFeatureCount = 1; dd.requiredFeatures = &f64; }
  dd.deviceLostCallbackInfo.mode = WGPUCallbackMode_AllowSpontaneous;
  dd.deviceLostCallbackInfo.callback = on_lost;
  dd.uncapturedErrorCallbackInfo.callback = on_uncaptured;
  WGPURequestDeviceCallbackInfo dcb = WGPU_REQUEST_DEVICE_CALLBACK_INFO_INIT;
  dcb.mode = WGPUCallbackMode_AllowProcessEvents;
  dcb.callback = on_device;
  dcb.userdata1 = &wd;
  wgpuAdapterRequestDevice(adapter, &dd, dcb);
  wait_for(&wd);
  if (!wd.ok || !wd.handle) { init_error = wd.message ? wd.message : copy_string("No GPU device"); goto done; }
  device = wd.handle;
  queue = wgpuDeviceGetQueue(device);

  WGPUBindGroupLayoutEntry entries[6];
  WGPUBufferBindingType types[6] = { WGPUBufferBindingType_Uniform, WGPUBufferBindingType_ReadOnlyStorage,
                                     WGPUBufferBindingType_Storage, WGPUBufferBindingType_ReadOnlyStorage,
                                     WGPUBufferBindingType_ReadOnlyStorage, WGPUBufferBindingType_Storage };
  for (int k = 0; k < 6; k++) {
    WGPUBindGroupLayoutEntry e = WGPU_BIND_GROUP_LAYOUT_ENTRY_INIT;
    e.binding = k;
    e.visibility = WGPUShaderStage_Compute;
    e.buffer.type = types[k];
    entries[k] = e;
  }
  WGPUBindGroupLayoutDescriptor ld = WGPU_BIND_GROUP_LAYOUT_DESCRIPTOR_INIT;
  ld.entryCount = 6;
  ld.entries = entries;
  layout = wgpuDeviceCreateBindGroupLayout(device, &ld);
  WGPUPipelineLayoutDescriptor pd = WGPU_PIPELINE_LAYOUT_DESCRIPTOR_INIT;
  pd.bindGroupLayoutCount = 1;
  pd.bindGroupLayouts = &layout;
  pipeline_layout = wgpuDeviceCreatePipelineLayout(device, &pd);
  no_tables = make_buffer(16, WGPUBufferUsage_Storage);
  /* (no groups; nowhere to note points) */
  no_palette = make_buffer(16, WGPUBufferUsage_Storage);
  no_misses = make_buffer(16, WGPUBufferUsage_Storage);

done:;
  char *e = init_error ? copy_string(init_error) : NULL;
  give_lock();
  return e;
}

/* A WGSL module, read and checked only (no pipeline): NULL, or why it
 * isn't valid. For the probe: this is the part of a compile where wgpu's
 * own code works on our shader (naga), in a couple of ms; making the
 * pipeline (translating it for Metal, Vulkan or DirectX 12, and the
 * driver compiling that: about 200 ms on an M5) is left to the app. */
char *fsgpu_check(const char *source) {
  take_lock();
  char *err = NULL;
  if (lost) { err = copy_string(lost); goto done; }
  scopes_begin();
  WGPUShaderSourceWGSL wgsl = WGPU_SHADER_SOURCE_WGSL_INIT;
  wgsl.code = (WGPUStringView){ source, WGPU_STRLEN };
  WGPUShaderModuleDescriptor md = WGPU_SHADER_MODULE_DESCRIPTOR_INIT;
  md.nextInChain = &wgsl.chain;
  WGPUShaderModule module = wgpuDeviceCreateShaderModule(device, &md);
  err = scopes_end();
  if (module) wgpuShaderModuleRelease(module);
done:
  give_lock();
  return err;
}

static WGPUComputePipeline make_pipeline(WGPUShaderModule module) {
  WGPUComputePipelineDescriptor cd = WGPU_COMPUTE_PIPELINE_DESCRIPTOR_INIT;
  cd.layout = pipeline_layout;
  cd.compute.module = module;
  cd.compute.entryPoint = (WGPUStringView){ "main", WGPU_STRLEN };
  return wgpuDeviceCreateComputePipeline(device, &cd);
}

/* How many compiles have been begun, and ended, without the lock: their
 * errors can turn up in another call's scopes (see fsgpu_run). */
static atomic_uint compiles_begun, compiles_ended;

/* A WGSL module, compiled: a pipeline, or NULL and why not (in *err).
 *
 * The driver's part, making the pipeline, can take long (seconds, some
 * shaders on some drivers), so it's done without the lock, that others
 * may draw meanwhile. So it's not in error scopes of its own, and an error
 * in it goes to another call's, or to on_uncaptured: whether there was one
 * is asked afterwards, by using the pipeline (which dispatches nothing);
 * and if so, what it was, by making it again, with the lock. */
WGPUComputePipeline fsgpu_compile(const char *source, char **err) {
  take_lock();
  WGPUComputePipeline pipeline = NULL;
  *err = NULL;
  if (lost) { *err = copy_string(lost); goto done; }
  scopes_begin();
  WGPUShaderSourceWGSL wgsl = WGPU_SHADER_SOURCE_WGSL_INIT;
  wgsl.code = (WGPUStringView){ source, WGPU_STRLEN };
  WGPUShaderModuleDescriptor md = WGPU_SHADER_MODULE_DESCRIPTOR_INIT;
  md.nextInChain = &wgsl.chain;
  WGPUShaderModule module = wgpuDeviceCreateShaderModule(device, &md);
  *err = scopes_end();
  if (!*err) {
    atomic_fetch_add(&compiles_begun, 1);
    give_lock();
    pipeline = make_pipeline(module);
    take_lock();
    scopes_begin();
    WGPUCommandEncoder enc = wgpuDeviceCreateCommandEncoder(device, NULL);
    WGPUComputePassEncoder pass = wgpuCommandEncoderBeginComputePass(enc, NULL);
    wgpuComputePassEncoderSetPipeline(pass, pipeline);
    wgpuComputePassEncoderEnd(pass);
    wgpuComputePassEncoderRelease(pass);
    WGPUCommandBuffer cmds = wgpuCommandEncoderFinish(enc, NULL);
    wgpuCommandEncoderRelease(enc);
    if (cmds) wgpuCommandBufferRelease(cmds);
    char *invalid = scopes_end();
    if (invalid) {
      free(invalid);
      wgpuComputePipelineRelease(pipeline);
      scopes_begin();
      pipeline = make_pipeline(module);
      *err = scopes_end();
    }
    atomic_fetch_add(&compiles_ended, 1);
  }
  if (module) wgpuShaderModuleRelease(module);
  if (*err && pipeline) { wgpuComputePipelineRelease(pipeline); pipeline = NULL; }
done:
  give_lock();
  return pipeline;
}

void fsgpu_release_pipeline(WGPUComputePipeline p) {
  take_lock();
  wgpuComputePipelineRelease(p);
  give_lock();
}

/* A buffer of read-only storage with these bytes (a kernel's arguments,
 * or a set of tables, to fill with fsgpu_write): NULL and why not. */
WGPUBuffer fsgpu_storage(uint64_t size, char **err) {
  take_lock();
  WGPUBuffer b = NULL;
  *err = NULL;
  if (lost) { *err = copy_string(lost); goto done; }
  if (size > max_binding) {
    char msg[200];
    snprintf(msg, sizeof msg, "its tables (%llu MB) are more than this GPU can use at once (%llu MB)",
             (unsigned long long)((size + 1048575) / 1048576), (unsigned long long)((max_binding + 1048575) / 1048576));
    *err = copy_string(msg);
    goto done;
  }
  scopes_begin();
  b = make_buffer(size, WGPUBufferUsage_Storage | WGPUBufferUsage_CopyDst);
  *err = scopes_end();
  if (*err) {
    char *e = *err;
    *err = copy_view("the GPU couldn't make room for it: ", (WGPUStringView){ e, WGPU_STRLEN });
    free(e);
    if (b) { wgpuBufferRelease(b); b = NULL; }
  }
done:
  give_lock();
  return b;
}

/* Bytes into a buffer, at an offset (a multiple of 4). */
void fsgpu_write(WGPUBuffer b, uint64_t offset, const uint8_t *bytes, size_t n) {
  take_lock();
  size_t whole = n / 4 * 4;
  if (whole) wgpuQueueWriteBuffer(queue, b, offset, bytes, whole);
  if (n > whole) {   /* (writes are of whole words) */
    uint8_t last[4] = {0};
    memcpy(last, bytes + whole, n - whole);
    wgpuQueueWriteBuffer(queue, b, offset + whole, last, 4);
  }
  give_lock();
}

void fsgpu_release_buffer(WGPUBuffer b) {
  take_lock();
  wgpuBufferDestroy(b);
  wgpuBufferRelease(b);
  give_lock();
}

/* A block: the kernel with its arguments and tables (NULL: none), these
 * parameters (80 bytes), over width x height pixels; its pixels into rgb
 * (3 bytes each, rows), their issues or'ed into *issues. NULL, or why
 * it couldn't. With a palette (a
 * kernel that looks autocolors up), the points it noted to add go in
 * `misses` (misses_bytes of them), read back with the pixels. */
static char *run_block(WGPUComputePipeline pipeline, WGPUBuffer args, WGPUBuffer tables,
                       const uint8_t *params, uint32_t width, uint32_t height,
                       uint8_t *rgb, uint32_t *issues,
                       const uint32_t *palette_words, uint32_t npalette,
                       uint8_t *misses, uint32_t misses_bytes) {
  take_lock();
  char *err = NULL;
  if (lost) { err = copy_string(lost); goto done; }
  uint64_t n = (uint64_t)width * height;
  int colors = palette_words != NULL;
  uint64_t extra = colors ? misses_bytes : 0;
  scopes_begin();
  WGPUBuffer uniform = make_buffer(80, WGPUBufferUsage_Uniform | WGPUBufferUsage_CopyDst);
  wgpuQueueWriteBuffer(queue, uniform, 0, params, 80);
  WGPUBuffer out = make_buffer(4 * n, WGPUBufferUsage_Storage | WGPUBufferUsage_CopySrc);
  WGPUBuffer read = make_buffer(4 * n + extra, WGPUBufferUsage_MapRead | WGPUBufferUsage_CopyDst);
  WGPUBuffer pal = no_palette, miss = no_misses;
  if (colors) {
    /* (a new buffer is zeroed: no points noted yet) */
    pal = make_buffer(npalette ? 4 * (uint64_t)npalette : 16, WGPUBufferUsage_Storage | WGPUBufferUsage_CopyDst);
    if (npalette) wgpuQueueWriteBuffer(queue, pal, 0, palette_words, 4 * (size_t)npalette);
    miss = make_buffer(misses_bytes, WGPUBufferUsage_Storage | WGPUBufferUsage_CopySrc);
  }
  WGPUBuffer buffers[6] = { uniform, args, out, tables ? tables : no_tables, pal, miss };
  WGPUBindGroupEntry entries[6];
  for (int k = 0; k < 6; k++) {
    WGPUBindGroupEntry e = WGPU_BIND_GROUP_ENTRY_INIT;
    e.binding = k;
    e.buffer = buffers[k];
    entries[k] = e;
  }
  WGPUBindGroupDescriptor bd = WGPU_BIND_GROUP_DESCRIPTOR_INIT;
  bd.layout = layout;
  bd.entryCount = 6;
  bd.entries = entries;
  WGPUBindGroup bind = wgpuDeviceCreateBindGroup(device, &bd);
  WGPUCommandEncoder enc = wgpuDeviceCreateCommandEncoder(device, NULL);
  WGPUComputePassEncoder pass = wgpuCommandEncoderBeginComputePass(enc, NULL);
  wgpuComputePassEncoderSetPipeline(pass, pipeline);
  wgpuComputePassEncoderSetBindGroup(pass, 0, bind, 0, NULL);
  wgpuComputePassEncoderDispatchWorkgroups(pass, (width + 7) / 8, (height + 7) / 8, 1);
  wgpuComputePassEncoderEnd(pass);
  wgpuComputePassEncoderRelease(pass);
  if (n) wgpuCommandEncoderCopyBufferToBuffer(enc, out, 0, read, 0, 4 * n);
  if (colors) wgpuCommandEncoderCopyBufferToBuffer(enc, miss, 0, read, 4 * n, extra);
  WGPUCommandBuffer cmds = wgpuCommandEncoderFinish(enc, NULL);
  wgpuCommandEncoderRelease(enc);
  wgpuQueueSubmit(queue, 1, &cmds);
  wgpuCommandBufferRelease(cmds);
  err = scopes_end();
  if (!err && n + extra) {
    struct waited w = {0};
    WGPUBufferMapCallbackInfo cb = WGPU_BUFFER_MAP_CALLBACK_INFO_INIT;
    /* (called from whichever thread's poll sees it done) */
    cb.mode = WGPUCallbackMode_AllowSpontaneous;
    cb.callback = on_map;
    cb.userdata1 = &w;
    wgpuBufferMapAsync(read, WGPUMapMode_Read, 0, 4 * n + extra, cb);
    /* (the GPU draws without the lock: other blocks go in meanwhile) */
    give_lock();
    while (!atomic_load(&w.done)) {
      wgpuDevicePoll(device, 0, NULL);
      if (!atomic_load(&w.done)) nap();
    }
    take_lock();
    if (!w.ok) err = w.message;
    else {
      const uint32_t *px = wgpuBufferGetConstMappedRange(read, 0, 4 * n + extra);
      uint32_t acc = 0;
      for (uint64_t k = 0; k < n; k++) {
        uint32_t p = px[k];
        rgb[3 * k] = p & 255; rgb[3 * k + 1] = (p >> 8) & 255; rgb[3 * k + 2] = (p >> 16) & 255;
        acc |= p >> 24;
      }
      *issues = acc;
      if (colors) memcpy(misses, (const uint8_t *)px + 4 * n, extra);
      wgpuBufferUnmap(read);
    }
  }
  if (!err && lost) err = copy_string(lost);
  wgpuBindGroupRelease(bind);
  wgpuBufferDestroy(uniform); wgpuBufferRelease(uniform);
  wgpuBufferDestroy(out); wgpuBufferRelease(out);
  wgpuBufferDestroy(read); wgpuBufferRelease(read);
  if (colors) {
    wgpuBufferDestroy(pal); wgpuBufferRelease(pal);
    wgpuBufferDestroy(miss); wgpuBufferRelease(miss);
  }
done:
  give_lock();
  return err;
}

/* (an error while something's compiled without the lock may be its, not
 * the block's: it's drawn again, once that's over) */
char *fsgpu_run(WGPUComputePipeline pipeline, WGPUBuffer args, WGPUBuffer tables,
                const uint8_t *params, uint32_t width, uint32_t height,
                uint8_t *rgb, uint32_t *issues,
                const uint32_t *palette_words, uint32_t npalette,
                uint8_t *misses, uint32_t misses_bytes) {
  unsigned ended = atomic_load(&compiles_ended);
  char *err = run_block(pipeline, args, tables, params, width, height, rgb, issues,
                        palette_words, npalette, misses, misses_bytes);
  unsigned begun = atomic_load(&compiles_begun);
  if (!err || begun == ended) return err;
  while ((int)(atomic_load(&compiles_ended) - begun) < 0) nap();
  free(err);
  return run_block(pipeline, args, tables, params, width, height, rgb, issues,
                   palette_words, npalette, misses, misses_bytes);
}

/* Whether shaders can have f64s (after fsgpu_init). */
int fsgpu_has_f64(void) { return has_f64; }

/* What GPU this is, and through which API ("" before fsgpu_init
 * succeeds): for messages. */
char *fsgpu_name(void) {
  take_lock();
  char *s;
  if (!adapter) s = copy_string("");
  else {
    WGPUAdapterInfo info = WGPU_ADAPTER_INFO_INIT;
    wgpuAdapterGetInfo(adapter, &info);
    const char *api = info.backendType == WGPUBackendType_Vulkan ? "Vulkan"
                    : info.backendType == WGPUBackendType_Metal ? "Metal"
                    : info.backendType == WGPUBackendType_D3D12 ? "Direct3D 12"
                    : info.backendType == WGPUBackendType_OpenGL ? "OpenGL"
                    : info.backendType == WGPUBackendType_OpenGLES ? "OpenGL ES" : "?";
    char *d = copy_view("", info.device);
    size_t n = strlen(d) + strlen(api) + 8;
    s = malloc(n);
    snprintf(s, n, "%s, on %s", d, api);
    free(d);
    wgpuAdapterInfoFreeMembers(info);
  }
  give_lock();
  return s;
}

/* wgpu's version (0xMMmmppqq), for Backend.WGPU's record of the shaders
 * that compiled safely. */
uint32_t fsgpu_version(void) { return wgpuGetVersion(); }

/* ---- the probe: compiling shaders in a child process ----
 *
 * When this program starts with FRACTALSTREAM_GPU_PROBE=1, it's
 * Backend.WGPU's probe: before main (and the Haskell runtime) runs, it
 * starts the GPU and answers on stdout, then reads and checks each shader
 * that comes in on stdin (fsgpu_check), answering for each, until stdin
 * closes. A shader
 * comes as its length (4 bytes, little-endian) and its UTF-8; an answer
 * is a status byte (0: fine, 1: an error) and the message's length and
 * bytes. If checking a shader panics, wgpu aborts this process, not the
 * app. */
static int read_all(void *p, size_t n) { return fread(p, 1, n, stdin) == n; }

static void answer(const char *err) {
  uint8_t status = err ? 1 : 0;
  uint32_t n = err ? (uint32_t)strlen(err) : 0;
  uint8_t len[4] = { n & 255, (n >> 8) & 255, (n >> 16) & 255, n >> 24 };
  fwrite(&status, 1, 1, stdout);
  fwrite(len, 1, 4, stdout);
  if (n) fwrite(err, 1, n, stdout);
  fflush(stdout);
}

__attribute__((constructor)) static void probe_server(void) {
  const char *flag = getenv("FRACTALSTREAM_GPU_PROBE");
  if (!flag || strcmp(flag, "1") != 0) return;
#if defined(_WIN32)
  _setmode(_fileno(stdin), _O_BINARY);
  _setmode(_fileno(stdout), _O_BINARY);
#endif
  char *e = fsgpu_init();
  answer(e);
  if (e) _Exit(0);
  for (;;) {
    uint8_t len[4];
    if (!read_all(len, 4)) break;
    uint32_t n = len[0] | (uint32_t)len[1] << 8 | (uint32_t)len[2] << 16 | (uint32_t)len[3] << 24;
    char *source = malloc((size_t)n + 1);
    if (!source || !read_all(source, n)) break;
    source[n] = 0;
    char *err = fsgpu_check(source);
    answer(err);
    free(err);
    free(source);
  }
  _Exit(0);   /* (no exit handlers: wgpu's own teardown is beside the point) */
}
