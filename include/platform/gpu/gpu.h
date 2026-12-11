#ifndef __PLATFORM_GPU_GPU_H
#define __PLATFORM_GPU_GPU_H

#include "data/result.h"
#include "data/option.h"
#include "data/slice.h"
#include "data/slice.h"
#include "platform/memory/allocator.h"

#include <stdbool.h>

/**
 * V2 API
 */
typedef enum : uint64_t {
    GPU_NOT_READY,
    GPU_TIMEOUT,
    GPU_EVENT_SET,
    GPU_EVENT_RESET,
    GPU_INCOMPLETE,
    GPU_ERROR_OUT_OF_HOST_MEMORY,
    GPU_ERROR_OUT_OF_DEVICE_MEMORY,
    GPU_ERROR_INITIALIZATION_FAILED,
    GPU_ERROR_DEVICE_LOST,
    GPU_ERROR_MEMORY_MAP_FAILED,
    GPU_ERROR_LAYER_NOT_PRESENT,
    GPU_ERROR_EXTENSION_NOT_PRESENT,
    GPU_ERROR_FEATURE_NOT_PRESENT,
    GPU_ERROR_INCOMPATIBLE_DRIVER,
    GPU_ERROR_TOO_MANY_OBJECTS,
    GPU_ERROR_FORMAT_NOT_SUPPORTED,
    GPU_ERROR_FRAGMENTED_POOL,
    GPU_ERROR_UNKNOWN,
    GPU_ERROR_VALIDATION_FAILED,
    GPU_ERROR_OUT_OF_POOL_MEMORY,
    GPU_ERROR_INVALID_EXTERNAL_HANDLE,
    GPU_ERROR_INVALID_OPAQUE_CAPTURE_ADDRESS,
    GPU_ERROR_FRAGMENTATION,
    GPU_PIPELINE_COMPILE_REQUIRED,
    GPU_ERROR_NOT_PERMITTED,
    GPU_ERROR_SURFACE_LOST,
    GPU_ERROR_NATIVE_WINDOW_IN_USE,
    GPU_SUBOPTIMAL,
    GPU_ERROR_OUT_OF_DATE,
    GPU_ERROR_INCOMPATIBLE_DISPLAY,
    GPU_INCOMPATIBLE_SHADER_BINARY,
} GpuError;

String view_error_string(GpuError error);

typedef struct {
    Result_t type;
    union {
        void* val;
        GpuError error;
    };
} GpuPtrResult;

// forward-declaration of window (platform/window/window.h)
struct PlWindow;

typedef struct {
    uint32_t width;
    uint32_t height;
} GpuExtent;

typedef struct {
    uint32_t width;
    uint32_t height;
    uint32_t depth;
} GpuExtent3D;

// Instances
typedef struct GpuInstance GpuInstance;
GpuPtrResult create_gpu_instance(Allocator* a);
void teardown_gpu_instance(GpuInstance* instance);

// Window System Interaction Surfaces
//typedef struct GpuSurface GpuSurface;
//GpuPtrResult create_window_surface(struct PlWindow* window, GpuInstance* instance);
//void destroy_window_surface(GpuSurface* surface);

// Physical & Logical Devices
typedef struct GpuPhysicalDevice GpuPhysicalDevice;
typedef struct GpuLogicalDevice GpuLogicalDevice;

typedef enum : uint64_t {
    GpuDeviceOther,
    GpuDeviceIntegratedGPU,
    GpuDeviceDiscreteGPU,
    GpuDeviceVirtualGPU,
    GpuDeviceCPU,
} GpuDeviceType;

typedef struct {
    String name;
    GpuDeviceType device_type;
    uint64_t max_push_data_size;
    uint64_t texture_descriptor_size;
    uint64_t sampler_descriptor_size;
    float timestamp_period_ns;
    uint32_t sub_texel_precision_bits;
    bool texture_compression_bc;
    bool texture_compression_astc;
    bool storage_input_output16;
} GpuDeviceInfo;

PtrSlice get_physical_devices(GpuInstance* instance, Allocator* a);
GpuDeviceInfo get_device_info(GpuPhysicalDevice* device);

GpuPtrResult create_logical_device(GpuPhysicalDevice* device, GpuInstance* instance);
void destroy_logical_device(GpuLogicalDevice* device);

GpuPhysicalDevice* get_physical_device(GpuLogicalDevice* device);
uint32_t get_texture_heap_alignment(GpuLogicalDevice* device);

// Swapchain & Render Views
// -------------------------
// Under this API, the swapchain is considered an operating system concern. From
// the perspective of the API, we only care about getting a texture we can
// render into from the swapchain.
// TODO: determine how much complexity from the swapchain we want here, or
// whether we want it elsewhere? (window api?)
typedef struct GpuSwapchain GpuSwapchain;
typedef struct GpuFrame GpuFrame;
GpuPtrResult create_swapchain(GpuLogicalDevice* device, struct PlWindow* window);
void destroy_swapchain(GpuSwapchain* swapchain);

typedef struct GpuRenderView GpuRenderView;
GpuRenderView* next_frame(GpuSwapchain* swapchain);
// TODO: why isn't the surface notifying us that is should be resized??
void resize_notify(GpuSwapchain* swapchain, GpuExtent extent);
void present(GpuSwapchain* swapchain);

// Memory & Resources
// ------------
// Three types of generic memory
//   - GPU only memmory (must use commands to copy from/to)
//   - Shared memory
//     - Default: fast for host to write, slow for host to read
//     - Writeback: 
typedef struct {
    size_t size;
    size_t align;
} SizeAlign;

typedef struct {
    uint64_t val;
} DeviceAddress;

typedef struct {
    DeviceAddress address;
    uint64_t size; // Number of bytes
} DeviceRange;

typedef struct GpuHeapOwner GpuHeapOwner;

typedef struct {
   void* host;
   DeviceAddress device;
   size_t memsize;
   GpuHeapOwner *owner;
} GpuHeap;

typedef enum : uint64_t {
  MemoryCpuVisible,
  MemoryWriteback,
  MemoryDevice,
  MemoryTextureDescriptor,
  MemorySamplerDescriptor,
} MemoryType;

GpuHeap create_device_heap(size_t size, size_t align, MemoryType type, GpuLogicalDevice* device);
void destroy_device_heap(GpuHeap address);

//  Textures
// ------------
// 

typedef enum : uint64_t {
    Format_R8_SRGB,
    Format_RG8_SRGB,
    Format_RGBA8_SRGB,
    Format_BGRA8_SRGB,

    Format_RGBA4_UNorm,
    Format_R5G5B5A1_UNorm,
    Format_R5G6B5_UNorm,

    Format_R8_UNorm,
    Format_RG8_UNorm,
    Format_RGBA8_UNorm,
    Format_BGRA8_UNorm,
    Format_R16_UNorm,
    Format_RG16_UNorm,
    Format_RGBA16_UNorm,

    Format_R8_UInt,
    Format_RG8_UInt,
    Format_RGBA8_UInt,
    Format_BGRA8_UInt,
    Format_R16_UInt,
    Format_RG16_UInt,
    Format_RGBA16_UInt,
    Format_R32_UInt,
    Format_RG32_UInt,
    Format_RGB32_UInt,
    Format_RGBA32_UInt,

    Format_R16_Float,
    Format_RG16_Float,
    Format_RGBA16_Float,
    Format_R32_Float,
    Format_RG32_Float,
    Format_RGB32_Float,
    Format_RGBA32_Float,

    Format_RGB10A2_UNorm,
    Format_RG11B10_Float,

    Format_D16_UNorm,
    Format_D24_UNorm_S8_UInt,
    Format_D32_Float,
    Format_S8_UInt,
    Format_D32_Float_S8_UInt,

    Format_EAC_RG,
    Format_ASTC_4x4_SRGB,
    Format_ASTC_4x4_UNorm,
    Format_BC3_SRGB,
    Format_BC3_UNorm,
    Format_BC5_RG,
    Format_BC6H_UFloat,
    Format_BC6H_SFloat,
    Format_BC7_SRGB,
    Format_BC7_UNorm,
    // Not a real format, just used to keep track of the number of formats.
    Format_Count,
} GpuFormat;

OPTION_TYPE(GpuFormat, GpuFormat);

typedef struct {
    GpuExtent block_extent;
    uint32_t bytes_per_block;
    bool depth;
    bool stencil;
} GpuTextureFormatInfo;

GpuTextureFormatInfo get_texture_format_info(GpuFormat format);

typedef enum : uint64_t {
    OpNever,
    OpLess,
    OpEqual,
    OpLessEqual,
    OpGreater,
    OpNotEqual,
    OpGreaterEqual,
    OpAlways
} GpuCompOp;
OPTION_TYPE(GpuCompOp, GpuCompOp);

typedef enum : uint64_t {
    Tx1d, Tx2d, Tx3d, TxCube, Tx2dArray, TxCubeArray,
} GpuTextureShape;

typedef enum : uint64_t {
    UsageNone                   = 0x0,
    UsageSampled                = 0x1,
    UsageStorage                = 0x2,
    UsageColourAttachment       = 0x4,
    UsageDepthStencilAttachment = 0x8,
    UsageTransferSource         = 0x10,
    UsageTransferDestination    = 0x20,
} GpuTextureUsage;

typedef struct GpuTexture GpuTexture;
typedef struct GpuTextureHeapOwner GpuTextureHeapOwner;

typedef struct {
    GpuTextureHeapOwner* owner;
    size_t memsize;
} GpuTextureHeap;

typedef struct {
    GpuTextureShape shape;
    uint32_t extent[3];
    uint32_t mip_levels;
    uint32_t layer_count;
    GpuFormat format;
    bool mutable_format;
    GpuTextureUsage usage;
} GpuTextureDescription;

typedef struct {
    uint32_t mip_level;
    uint32_t base_slice; // Physical array slice; cube faces are individual slices.
    uint32_t slice_count; // Zero selects every remaining physical slice.
    GpuExtent3D offset;
    GpuExtent3D extent; // Zero components select the remaining mip extent.
    uint64_t row_pitch_bytes;   // Zero is tightly packed.
    uint64_t slice_pitch_bytes; // Zero is tightly packed.
} TextureCopyDesc;

typedef enum : uint64_t {
    TDescSampled, TDescStorage
} GpuTextureDescriptorType;

typedef enum : uint64_t {
    TxAAutomatic,  TxAColour, TxADepth, TxAStencil
} GpuTextureAspect;

typedef struct {
    GpuFormatOption format; // Undefined inherits the texture format.
    GpuTextureAspect aspect; // Automatic selects color, or depth before stencil.
    uint32_t base_mip;
    uint32_t mip_count; // Zero selects every remaining mip level.
    uint32_t base_layer; // Vulkan array layer; cube faces are individual layers.
    uint32_t layer_count; // Vulkan array layers; zero selects every remaining layer.
} GpuTextureDescriptorDescription;

typedef enum : uint64_t {
    AMRepeat, AMMirroredRepeat, AMClampToEdge
} GpuAddressMode;

typedef enum : uint64_t {
    Nearest, Linear,
} GpuFilter;

typedef struct {
    GpuFilter min_filter;
    GpuFilter mag_filter;
    GpuFilter mip_filter;
    GpuAddressMode address_u;
    GpuAddressMode address_v;
    GpuAddressMode address_w;
    bool anisotropic;
    GpuCompOpOption comp;
} GpuSamplerDescription;

typedef struct {
    uint32_t mip_level;
    uint32_t slice; // Physical array slice; cube faces are individual slices.
} GpuRenderViewDescription;

GpuTextureHeap create_texture_heap(size_t memsize, GpuLogicalDevice* device);
void destroy_texture_heap(GpuTextureHeap heap);

SizeAlign get_texture_size_align(GpuTextureDescription desc, GpuLogicalDevice* device);
GpuTexture* create_texture(GpuTextureDescription desc, GpuTextureHeap heap, uint64_t offset);
void destroy_texture(GpuTexture* texture);

GpuRenderView* create_render_view(GpuTexture* texture, GpuRenderViewDescription desc);
void destroy_render_view(GpuRenderView* render_view);

void write_texture_descriptor(void* cpu_destination, GpuTexture* texture,
                              GpuTextureDescriptorType type,
                              GpuTextureDescriptorDescription desc,
                              GpuLogicalDevice* device);
void write_sampler_descriptor(void* cpu_destination, GpuSamplerDescription desc, GpuLogicalDevice* device);


//  Pipelines
// ------------
typedef enum : uint64_t {
  CullCCW,
  CullCW,
  CullAll,
  CullNone,
} GpuCull;

typedef enum : uint64_t {
  BlendAdd,
  BlendSubtract,
  BlendRevSubtract,
  BlendMin,
  BlendMax,
} GpuBlendOp;

typedef enum : uint64_t {
  FactorZero,
  FactorOne,
  FactorSrcColour,
  FactorDstColour,
  FactorSrcAlpha,
  FactorDstAlpha,
  FactorOneMinusSrcColour,
  FactorOneMinusDstColour,
  FactorOneMinusSrcAlpha,
  FactorOneMinusDstAlpha,
  FactorSrcAlphaSaturate,
} GpuBlendFactor;

typedef struct {
    GpuBlendFactor source;
    GpuBlendFactor destination;
    GpuBlendOp operation;
} BlendComponentState;

typedef struct {
    BlendComponentState colour;
    BlendComponentState alpha;
} GpuBlendState;
OPTION_TYPE(GpuBlendState, GpuBlendState);

typedef struct {
    GpuFormat format;
    GpuBlendStateOption blend;
    uint8_t write_mask;
} GpuColourTarget;
SLICE_TYPE(GpuColourTarget, GpuColourTarget);

typedef struct {
    float constant;
    float clamp;
    float slope;
} GpuDepthBias;
OPTION_TYPE(GpuDepthBias, GpuDepthBias);

typedef struct {
    GpuCull cull;
    GpuFormatOption depth_format;
    GpuDepthBiasOption depth_bias;
    GpuFormatOption stencil_format;
    GpuColourTargetSlice colour_targets;
} GpuRasterDescription;

typedef struct GpuPipeline GpuPipeline;
GpuPipeline* create_compute_pipeline(U32Slice computeIR, GpuLogicalDevice* device);
GpuPipeline* create_graphics_pipeline(U32Slice vertexIR, U32Slice pixelIR, GpuRasterDescription desc, bool is_meshlet, GpuLogicalDevice* device);
void destroy_pipeline(GpuPipeline* pipeline, GpuLogicalDevice* device);

// Semaphores
// -----------
// 
typedef struct GpuSemaphore GpuSemaphore;
GpuSemaphore* create_semaphore(GpuLogicalDevice* device, uint64_t init_value);
void wait_semaphore(GpuLogicalDevice* device, GpuSemaphore* sema, uint64_t value);
void destroy_semaphore(GpuLogicalDevice* device, GpuSemaphore* sema);

// Get & Submit Command Buffers
// ---------------------------------
// In Vulkan, queues are created at the same time as devices. 
// The GPU API creates a single queue associated with the device, 
// meaning that we can just submit commands directly to the device. In the future, this
// may be expanded, if the flexibility of multible queues is justified.
typedef struct GpuCommandBuffer GpuCommandBuffer;

GpuCommandBuffer* start_recording_commands(GpuLogicalDevice* device);
void submit_commands(GpuLogicalDevice* device, PtrSlice command_buffers, GpuSemaphore* semaphore, uint64_t value);

// Commands
// ---------
// 
// TODO: stage meshlet shader??
// TODO: stage acceleration structure??
// State Objects
// --------------

typedef enum : uint64_t {
    StKeep,
    StZero,
    StReplace,
    StIncrementClamp,
    StDecrementClamp,
    StInvert,
    StIncrementWrap,
    StDecrementWrap,
} StencilOp;

typedef enum : uint64_t {
    // Specifically designed so that the values match/can be cast to
    // the vulkan equivalents
    StNone =              0,
    StIndirect =          1 << 0,
    StIndexInput =        1 << 1,
    StVertex =            1 << 2,
    StTask =              1 << 3,
    StMesh =              1 << 4,
    StDepthStencilTests = 1 << 5,
    StFragment =          1 << 6,
    StColourOutput =      1 << 7,
    StCompute =           1 << 8,
    StTransfer =          1 << 9,
    StHost =              1 << 10, // Barrier destination only, paired with host_read.
    StAllCommands =       1 << 11, // All GPU command stages; excludes host.
} GpuStage;

// TODO: acceleration structure.
typedef enum : uint64_t {
    AccNone =              0,
    AccTransferRead =      1 << 0,
    AccTransferWrite =     1 << 1,
    AccShaderRead =        1 << 2,
    AccShaderWrite =       1 << 3,
    AccColourRead =        1 << 4,
    AccColourWrite =       1 << 5,
    AccDepthStencilRead =  1 << 6,
    AccDepthStencilWrite = 1 << 7,
    AccIndirectRead =      1 << 8,
    AccIndexRead =         1 << 9,
    AccHostRead =          1 << 10,
    AccDescriptorRead =    1 << 11,
} GpuAccess; 

// TODO: investigate what signals need adding (if any)
typedef enum : uint64_t {
  SignalAtomicSet,
  SignalAtomicMax,
  SignalAtomicOr
} GpuSignal;

typedef enum : uint64_t {
    LOpLoad,
    LOpClear,
    LOpDiscard,
} LoadOp;

typedef enum : uint64_t {
    SOpStore,
    SOpDiscard,
} StoreOp;

typedef struct {
    float x;
    float y;
    float z;
    float w;
} Vec4f;

typedef struct {
    GpuRenderView* render_view;
    LoadOp load;
    StoreOp store;
    Vec4f clear;
} GpuColourAttachment;
SLICE_TYPE(GpuColourAttachment, ColourAttachment)

typedef struct {
    GpuRenderView* render_view;
    LoadOp load;
    StoreOp store;
    float clear;
} GpuDepthAttachment;
OPTION_TYPE(GpuDepthAttachment, GpuDepthAttachment)

typedef struct {
    GpuRenderView* render_view;
    LoadOp load;
    StoreOp store;
    uint8_t clear;
} GpuStencilAttachment;
OPTION_TYPE(GpuStencilAttachment, GpuStencilAttachment)

typedef struct {
    ColourAttachmentSlice colours;
    GpuDepthAttachmentOption depth;
    GpuStencilAttachmentOption stencil;
} GpuRenderDesc;

typedef enum {IdxU16, IdxU32} IndexType;

/*
 * These are for signalling GPU/GPU dependencies. The barrier is for use within
 * a command buffer recording, whereas (I think) the signal after/wait before
 * can be used between queues? (maybe??)
 */
void barrier(GpuCommandBuffer* cb, GpuStage before, GpuAccess before_access, GpuStage after, GpuAccess after_access);
//void signal_after(GpuCommandBuffer* cb, GpuStage before, void *ptrGpu, uint64_t value, GpuSignal signal);
//void wait_before(GpuCommandBuffer* cb, GpuStage after, void *ptrGpu, uint64_t value, GpuCompOp op, GpuHazardFlags hazards, uint64_t mask);

typedef struct {
    float x;
    float y;
    float width;
    float height;
    float min_depth;
    float max_depth;
} GpuViewport;

typedef struct {
    int32_t x;
    int32_t y;
    uint32_t width;
    uint32_t height;
} GpuScissor;

typedef struct {
    GpuCompOp compare;
    StencilOp fail;
    StencilOp pass;
    StencilOp depth_fail;
    uint8_t reference;
} StencilFaceState;

typedef struct {
    bool depth_test;
    bool depth_write;
    GpuCompOp depth_compare;
    bool stencil_test;
    uint8_t stencil_read_mask;
    uint8_t stencil_write_mask;
    StencilFaceState front;
    StencilFaceState back;
} GpuDepthStencilState;

// Generic commands: pipeline etc.
void set_pipeline(GpuCommandBuffer* cb, GpuPipeline* pipeline);
void set_viewport(GpuCommandBuffer* cb, GpuViewport viewport);
void set_scissor(GpuCommandBuffer* cb, GpuScissor scissor);
void set_depth_stencil(GpuCommandBuffer* cb, GpuDepthStencilState depth_stencil);

void set_texture_descriptor_heap(GpuCommandBuffer* commands, DeviceRange heap);
void set_sampler_descriptor_heap(GpuCommandBuffer* commands, DeviceRange heap);

void copy_memory(GpuCommandBuffer* cb, DeviceRange source, DeviceRange destination);
void copy_memory_to_texture(GpuCommandBuffer* cb, DeviceRange source, GpuTexture* destination, TextureCopyDesc copy);
void copy_texture_to_memory(GpuCommandBuffer* cb, GpuTexture* source, DeviceRange destination, TextureCopyDesc copy);

// Dispatch Shaders (graphics/compute)
typedef struct {
    uint32_t x;
    uint32_t y;
    uint32_t z;
} UVec3;
void dispatch(GpuCommandBuffer* cb, U8Slice data, UVec3 group_count);
void dispatch_indirect(GpuCommandBuffer* cb, U8Slice data, DeviceRange arguments);

void draw(GpuCommandBuffer *commands, U8Slice data,
          uint32_t vertex_count, uint32_t instance_count,
          uint32_t first_vertex, uint32_t first_instance);
void draw_indexed(GpuCommandBuffer *cb, U8Slice data, DeviceRange indices,
                  IndexType type, uint32_t index_count, uint32_t instance_count,
                  uint32_t first_index, int32_t vertex_offset,
                  uint32_t first_instance);
void draw_indirect(GpuCommandBuffer* cb, U8Slice data, DeviceRange arguments, uint32_t draw_count, uint32_t stride);
void draw_indexed_indirect(GpuCommandBuffer* cb, U8Slice data, DeviceRange indices,
                           IndexType type, DeviceRange arguments,
                           uint32_t draw_count, uint32_t stride);

// Graphics Commands
void start_render_pass(GpuCommandBuffer* cb, GpuRenderDesc desc);
void end_render_pass(GpuCommandBuffer* cb);

//void set_depth_stencil_state(GpuCommandBuffer* cb, GpuDepthStencilState state);
//void set_blend_state(GpuCommandBuffer* cb, GpuBlendState state); 

#endif
