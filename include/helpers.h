#include <SDL3/SDL.h>

void wrapper_SDL_GUIDToString(Uint8 *guid_data, char *pszGUID, int cbGUID); 
void wrapper_SDL_StringToGUID(const char *pchGUID, Uint8 *guid_data);
void wrapper_SDL_GetJoystickGUID(SDL_Joystick *joystick, Uint8 *out16);
void wrapper_SDL_GetJoystickGUIDForID(SDL_JoystickID instance_id, Uint8 *out16);
void wrapper_SDL_GetGamepadGUIDForID(SDL_JoystickID instance_id, Uint8 *out16);
char *wrapper_SDL_GetGamepadMappingForGUID(const Uint8 *guid16);
void wrapper_SDL_GetJoystickGUIDInfo(const Uint8 *guid16, Uint16 *vendor, Uint16 *product,
                                     Uint16 *version, Uint16 *crc16);
void wrapper_SDL_SetGPUBlendConstants(SDL_GPURenderPass *render_pass, const SDL_FColor *color);

int wrapper_SDL_swprintf(wchar_t *dst, size_t maxlen, const wchar_t *fmt, ...);
int wrapper_SDL_vswprintf(wchar_t *dst, size_t maxlen, const wchar_t *fmt, va_list ap);


void wrapper_SDL_RenderDebugTextFormat(SDL_Renderer *renderer, float x, float y, const char *str);

SDL_Thread* wrapper_SDL_CreateThread(SDL_ThreadFunction fn, const char *name, void *data);
SDL_Thread* wrapper_SDL_CreateThreadWithProperties(SDL_PropertiesID props);

size_t wrapper_SDL_IOprintf(SDL_IOStream *context, const char *str);

// Haskell-friendly wrapper for SDL_GetWindowICCProfile
void* wrapper_SDL_GetWindowICCProfile(SDL_Window *window, size_t *size);

// Haskell-friendly wrapper for SDL_LogCritical (variadic)
void wrapper_SDL_LogCallbackException(const char *msg);

// Wrappers for macros in SDL_Atomic
void wrapper_SDL_CompilerBarrier(void);
void wrapper_SDL_MemoryBarrierAcquire(void);
void wrapper_SDL_MemoryBarrierRelease(void);
void wrapper_SDL_CPUPauseInstruction(void);

// Wrapper for a macro in SDL_Assert
void wrapper_SDL_TriggerBreakpoint(void);

// cbits/stb_image_wrapper.c
float *hs_stbi_loadf_wrapper(const char *fullPath, int *pWidth, int *pHeight, int *pChannelsInFile,
                             int desiredChannels);
