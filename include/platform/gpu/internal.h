#include "data/meta/array_header.h"
#include "platform/machine_info.h"


#ifndef WINDOW_SYSTEM
#define NO_PLATFORM_AVAILABLE
#elif (OS_FAMILY == UNIX) && (WINDOW_SYSTEM == 1)
#define VK_USE_PLATFORM_XLIB_KHR
#elif (OS_FAMILY == UNIX) && (WINDOW_SYSTEM == 2)
#define VK_USE_PLATFORM_WAYLAND_KHR
#elif OS_FAMILY == WINDOWS
#define VK_USE_PLATFORM_WIN32_KHR
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#ifndef NOMINMAX
#define NOMINMAX
#endif
#else 
#error "unrecognized OS"
#endif

#define VK_ENABLE_BETA_EXTENSIONS
//#define VK_NO_PROTOTYPES
#include <vulkan/vulkan.h>

#include "data/meta/array_header.h"
#include "data/meta/amap_header.h"

#include "platform/gpu/gpu.h"
#include "platform/window/internal.h"

#define MAX_COLOUR_ATTACHMENTS 8
#define ADDRESS_FLAGS (VK_ADDRESS_COMMAND_FULLY_BOUND_BIT_KHR)
#define FORMAT_COUNT ((uint32_t)Format_Count)

// Instance & Devices
struct GpuInstance {
    VkInstance vk_instance;
    Allocator* gpa;

    size_t num_devices;
    GpuPhysicalDevice* devices;
};

// Use this to store device properties, so when we need them we don't have to
// re-query the API. 
struct GpuPhysicalDevice {
    VkPhysicalDevice device;
    VkPhysicalDeviceProperties properties;
    VkPhysicalDeviceMemoryProperties memory_properties;
    VkPhysicalDeviceDescriptorHeapPropertiesEXT heap_properties;

    GpuDeviceInfo info; 
};

typedef struct {
    VkQueue queue;
    uint32_t queue_family;
    GpuLogicalDevice* device;
} GpuQueue;

struct GpuCommandBuffer {
    GpuQueue* queue;
    VkCommandBuffer buffer;

    // TODO: investigate the following
    // Each command buffer owns its' own pool so recording needs no
    // cross-thread synchronization
    VkCommandPool pool;
    GpuLogicalDevice* device;

    // State
    GpuPipeline* current_pipeline;
    bool rendering;
};

typedef struct {
    GpuCommandBuffer* commands;
    uint64_t value;
} PendingBuffer;

ARRAY_HEADER(PendingBuffer, pbuf, PendingBuffer);
AMAP_HEADER(GpuSemaphore*, PendingBufferArray, sem_bufs, SemBufs);

typedef struct {
    PFN_vkWriteSamplerDescriptorsEXT vkWriteSamplerDescriptorsEXT;
    PFN_vkWriteResourceDescriptorsEXT vkWriteResourceDescriptorsEXT;
    PFN_vkCmdBindSamplerHeapEXT vkCmdBindSamplerHeapEXT;
    PFN_vkCmdBindResourceHeapEXT vkCmdBindResourceHeapEXT;
    PFN_vkCmdPushDataEXT vkCmdPushDataEXT;
    PFN_vkCmdBindIndexBuffer3KHR vkCmdBindIndexBuffer3KHR;
    PFN_vkCmdDrawIndirect2KHR vkCmdDrawIndirect2KHR;
    PFN_vkCmdDrawIndexedIndirect2KHR vkCmdDrawIndexedIndirect2KHR;
    PFN_vkCmdDispatchIndirect2KHR vkCmdDispatchIndirect2KHR;
    // TODO: meshlet functions...
    PFN_vkCmdCopyMemoryKHR vkCmdCopyMemoryKHR;
    PFN_vkCmdCopyMemoryToImageKHR vkCmdCopyMemoryToImageKHR;
    PFN_vkCmdCopyImageToMemoryKHR vkCmdCopyImageToMemoryKHR;
} DeviceFunctions;

typedef struct GpuTextureInitializationList GpuTextureInitializationList;
typedef struct GpuTextureInitialization GpuTextureInitialization;

struct GpuTextureInitialization {
    VkImage image;
    VkImageAspectFlags aspect_mask;
    uint32_t mip_levels;
    uint32_t array_layers;
    GpuTextureInitialization* previous;
    GpuTextureInitialization* next;
    GpuTextureInitializationList* owner;
};

struct GpuTextureInitializationList {
    GpuTextureInitialization* first;
    GpuTextureInitialization* last;
};

void append_texture_initialization(GpuTextureInitializationList* list, GpuTextureInitialization* initialization);
void remove_texture_initialization(GpuTextureInitialization* initialization);

struct GpuLogicalDevice {
    VkDevice device;
    GpuInstance* instance;
    Allocator* gpa; // Allocator is accessed often, so keep it high up.

    PtrArray swapchains;
    // The api exposes a sort of 'automatic' command buffer management: you
    // simply request a new command buffer from a queue, then submit a command
    // buffer (at which point it is considered done/discarded)
    //
    // Internally, we maintain an array of usable command buffers (returned when
    // asking for a new one).
    // Once a command buffers has been submitted, we cannot reuse that buffer
    // until it is not completed. We thus command buffers that are waiting to
    // complete. These pending buffers are stored in a map based off of the
    // semaphore they will signal, so when we are signalled by a semaphore, we
    // can pop off all buffers that are attached to it.
    PtrArray usable_buffers;
    SemBufsAMap pending_buffers;

    GpuQueue queue;
    GpuTextureInitializationList pending_texture_initializations;
    
    // Instead of needing to re-query the physical device for it's properties,
    // we store them here. We also store some cached data about the device
    GpuPhysicalDevice* physical_device;
    VkFormatFeatureFlags2* format_features;
    uint32_t texture_memory_type;
    uint32_t texture_heap_alignment;

    // Function pointers for extensions we need go here.
    DeviceFunctions fns;
};

// called during device creation
void initialize_pipeline_layouts(GpuLogicalDevice* device);
void deinitialize_pipeline_layouts(GpuLogicalDevice* device);

// Surfaces
struct GpuSurface {
    VkSurfaceKHR surface;
    PlWindow* window;
    GpuInstance* instance;
};

typedef struct {
    VkSemaphore acquired;
    VkSemaphore rendered;
    VkFence presented;
    bool present_pending;
} GpuPresentContext;

struct GpuRenderView { 
    GpuLogicalDevice* device;
    VkImageView image_view;
    GpuExtent extent;
    GpuSwapchain* swapchain;
};

// Swapchain
struct GpuSwapchain {
    // Context 
    VkSwapchainKHR swapchain;
    VkSurfaceKHR surface;
    PlWindow* window;
    GpuLogicalDevice* device;
    GpuExtent extent;

    // Current State - will change as program executes
    uint32_t next_present_context;
    uint32_t current_present;
    uint32_t current_image;
    bool acquired;
    bool recreate_required;

    // Needed for wrapping presentation/submission cleanly
    uint32_t num_images;
    VkImage* images;
    GpuRenderView* render_views;
    GpuPresentContext* present_contexts;
    // When uninitialized, images will have layout 'undefined'. 
    // After that, they will have layout 'present source'. We need this
    // information, so store it here.
    bool* initialized; 

    // If we try begin a render pass with a command buffer and an attachment
    // points to the swapchain, and the swapchain hasn't been transitioned
    // to a new layout, this claimed_by will be set, to record the command
    // buffer which is rendering to the swapchain.
    // If the swapchain has been claimed by a different command buffer, we
    // return an error.
    GpuCommandBuffer* claimed_by;
};

// Textures
struct GpuTexture {
    GpuLogicalDevice* device;
    VkImage image;
    uint32_t width;
    uint32_t height;
    uint32_t depth;
    uint32_t layer_count;
    GpuTextureShape shape;
    GpuFormat format;
    GpuTextureInitialization initialization;
};

// Pipeline
struct GpuPipeline {
    VkPipeline pipeline;
    VkPipelineBindPoint bind_point;
};

// Semaphores
struct GpuSemaphore {
    VkSemaphore semaphore;
};

// Conversions & Utility, used by internal functions
GpuError convert_error_type(VkResult desc);
#define CHECK_RESULT(result) {if (result != VK_SUCCESS) { return (GpuPtrResult) { .type = Err, .error = convert_error_type(result),};}};

VkCullModeFlags cull_to_vk(GpuCull cull);
VkCullModeFlags blend_factor_to_vk(GpuBlendFactor blend);
VkBlendOp blend_op_to_vk(GpuBlendOp op);
VkAttachmentLoadOp load_op_to_vk(LoadOp op);
VkAttachmentStoreOp store_op_to_vk(StoreOp op);
VkFormat format_to_vk(GpuFormat format);
VkImageViewType texshape_to_vk_view(GpuTextureShape type);
VkImageType texshape_to_vk(GpuTextureShape type);
VkPipelineStageFlags2 stage_to_vk(GpuStage);
VkAccessFlags2 access_to_vk(GpuAccess);

// Get information about things in useful formats
uint32_t popcount(uint32_t value);
bool has_depth_aspect(GpuFormat format);
bool has_stencil_aspect(GpuFormat format);
VkImageAspectFlags image_aspects(GpuFormat format);
VkMemoryRequirements image_memory_requirements(GpuLogicalDevice* device, const VkImageCreateInfo image_info);
VkFormatFeatureFlags2 required_format_features(GpuTextureUsage usage);

bool find_memory_type(uint32_t bits, VkMemoryPropertyFlags required, VkMemoryPropertyFlags preferred, VkDeviceSize minimum_heap_size,
                      uint32_t* output, VkMemoryPropertyFlags avoided, GpuLogicalDevice* device);
