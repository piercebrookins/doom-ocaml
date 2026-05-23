#define SDL_MAIN_HANDLED
#include <SDL.h>
#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <stdint.h>
#include <stdlib.h>

typedef struct {
  SDL_Window *window;
  SDL_Renderer *renderer;
} doomport_sdl_window;

static doomport_sdl_window *window_of_value(value v) {
  return (doomport_sdl_window *)(intptr_t)Nativeint_val(v);
}

static SDL_AudioDeviceID audio_of_value(value v) {
  return (SDL_AudioDeviceID)Nativeint_val(v);
}

CAMLprim value doomport_sdl_init(value title_v, value width_v, value height_v) {
  CAMLparam3(title_v, width_v, height_v);
  SDL_SetMainReady();
  SDL_SetHint(SDL_HINT_RENDER_DRIVER, "software");
  if (SDL_Init(SDL_INIT_VIDEO | SDL_INIT_EVENTS) != 0) {
    caml_failwith(SDL_GetError());
  }
  doomport_sdl_window *handle =
      (doomport_sdl_window *)calloc(1, sizeof(doomport_sdl_window));
  if (!handle) {
    SDL_Quit();
    caml_failwith("SDL handle allocation failed");
  }
  handle->window =
      SDL_CreateWindow(String_val(title_v), SDL_WINDOWPOS_CENTERED,
                       SDL_WINDOWPOS_CENTERED, Int_val(width_v), Int_val(height_v),
                       SDL_WINDOW_SHOWN);
  if (!handle->window) {
    free(handle);
    SDL_Quit();
    caml_failwith(SDL_GetError());
  }
  handle->renderer =
      SDL_CreateRenderer(handle->window, -1, SDL_RENDERER_ACCELERATED);
  if (!handle->renderer) {
    SDL_DestroyWindow(handle->window);
    free(handle);
    SDL_Quit();
    caml_failwith(SDL_GetError());
  }
  CAMLreturn(caml_copy_nativeint((intnat)(intptr_t)handle));
}

CAMLprim value doomport_sdl_init_audio(value sample_rate_v) {
  CAMLparam1(sample_rate_v);
  SDL_SetMainReady();
  if (SDL_InitSubSystem(SDL_INIT_AUDIO) != 0) {
    caml_failwith(SDL_GetError());
  }
  SDL_AudioSpec want;
  SDL_zero(want);
  want.freq = Int_val(sample_rate_v);
  want.format = AUDIO_S16SYS;
  want.channels = 2;
  want.samples = 512;
  SDL_AudioDeviceID device = SDL_OpenAudioDevice(NULL, 0, &want, NULL, 0);
  if (!device) {
    caml_failwith(SDL_GetError());
  }
  SDL_PauseAudioDevice(device, 0);
  CAMLreturn(caml_copy_nativeint((intnat)device));
}

CAMLprim value doomport_sdl_queue_audio(value audio_v, value pcm_v) {
  CAMLparam2(audio_v, pcm_v);
  SDL_AudioDeviceID device = audio_of_value(audio_v);
  if (SDL_QueueAudio(device, Bytes_val(pcm_v), caml_string_length(pcm_v)) != 0) {
    caml_failwith(SDL_GetError());
  }
  CAMLreturn(Val_unit);
}

CAMLprim value doomport_sdl_close_audio(value audio_v) {
  CAMLparam1(audio_v);
  SDL_AudioDeviceID device = audio_of_value(audio_v);
  if (device) {
    SDL_CloseAudioDevice(device);
  }
  CAMLreturn(Val_unit);
}

CAMLprim value doomport_sdl_clear(value window_v, value r_v, value g_v, value b_v) {
  CAMLparam4(window_v, r_v, g_v, b_v);
  doomport_sdl_window *handle = window_of_value(window_v);
  SDL_SetRenderDrawColor(handle->renderer, Int_val(r_v), Int_val(g_v),
                         Int_val(b_v), 255);
  SDL_RenderClear(handle->renderer);
  CAMLreturn(Val_unit);
}

CAMLprim value doomport_sdl_draw_line(value window_v, value x1_v, value y1_v,
                                      value x2_v, value y2_v, value r_v,
                                      value g_v, value b_v) {
  CAMLparam5(window_v, x1_v, y1_v, x2_v, y2_v);
  CAMLxparam3(r_v, g_v, b_v);
  doomport_sdl_window *handle = window_of_value(window_v);
  SDL_SetRenderDrawColor(handle->renderer, Int_val(r_v), Int_val(g_v),
                         Int_val(b_v), 255);
  SDL_RenderDrawLine(handle->renderer, Int_val(x1_v), Int_val(y1_v),
                     Int_val(x2_v), Int_val(y2_v));
  CAMLreturn(Val_unit);
}

CAMLprim value doomport_sdl_draw_line_byte(value *argv, int argn) {
  (void)argn;
  return doomport_sdl_draw_line(argv[0], argv[1], argv[2], argv[3], argv[4],
                                argv[5], argv[6], argv[7]);
}

CAMLprim value doomport_sdl_fill_rect(value window_v, value x_v, value y_v,
                                      value w_v, value h_v, value r_v,
                                      value g_v, value b_v) {
  CAMLparam5(window_v, x_v, y_v, w_v, h_v);
  CAMLxparam3(r_v, g_v, b_v);
  doomport_sdl_window *handle = window_of_value(window_v);
  SDL_Rect rect = {Int_val(x_v), Int_val(y_v), Int_val(w_v), Int_val(h_v)};
  SDL_SetRenderDrawColor(handle->renderer, Int_val(r_v), Int_val(g_v),
                         Int_val(b_v), 255);
  SDL_RenderFillRect(handle->renderer, &rect);
  CAMLreturn(Val_unit);
}

CAMLprim value doomport_sdl_fill_rect_byte(value *argv, int argn) {
  (void)argn;
  return doomport_sdl_fill_rect(argv[0], argv[1], argv[2], argv[3], argv[4],
                                argv[5], argv[6], argv[7]);
}

CAMLprim value doomport_sdl_draw_rgba(value window_v, value pixels_v,
                                      value src_w_v, value src_h_v, value dst_x_v,
                                      value dst_y_v, value dst_w_v,
                                      value dst_h_v) {
  CAMLparam5(window_v, pixels_v, src_w_v, src_h_v, dst_x_v);
  CAMLxparam3(dst_y_v, dst_w_v, dst_h_v);
  doomport_sdl_window *handle = window_of_value(window_v);
  int src_w = Int_val(src_w_v);
  int src_h = Int_val(src_h_v);
  if (src_w <= 0 || src_h <= 0) {
    CAMLreturn(Val_unit);
  }
  if (caml_string_length(pixels_v) < src_w * src_h * 4) {
    caml_failwith("RGBA buffer is smaller than source dimensions");
  }
  SDL_Texture *texture =
      SDL_CreateTexture(handle->renderer, SDL_PIXELFORMAT_RGBA32,
                        SDL_TEXTUREACCESS_STATIC, src_w, src_h);
  if (!texture) {
    caml_failwith(SDL_GetError());
  }
  SDL_SetTextureBlendMode(texture, SDL_BLENDMODE_BLEND);
  if (SDL_UpdateTexture(texture, NULL, Bytes_val(pixels_v), src_w * 4) != 0) {
    const char *error = SDL_GetError();
    SDL_DestroyTexture(texture);
    caml_failwith(error);
  }
  SDL_Rect dst = {Int_val(dst_x_v), Int_val(dst_y_v), Int_val(dst_w_v),
                  Int_val(dst_h_v)};
  if (SDL_RenderCopy(handle->renderer, texture, NULL, &dst) != 0) {
    const char *error = SDL_GetError();
    SDL_DestroyTexture(texture);
    caml_failwith(error);
  }
  SDL_DestroyTexture(texture);
  CAMLreturn(Val_unit);
}

CAMLprim value doomport_sdl_draw_rgba_byte(value *argv, int argn) {
  (void)argn;
  return doomport_sdl_draw_rgba(argv[0], argv[1], argv[2], argv[3], argv[4],
                                argv[5], argv[6], argv[7]);
}

CAMLprim value doomport_sdl_present(value window_v) {
  CAMLparam1(window_v);
  doomport_sdl_window *handle = window_of_value(window_v);
  SDL_RenderPresent(handle->renderer);
  CAMLreturn(Val_unit);
}

CAMLprim value doomport_sdl_read_pixels(value window_v, value width_v,
                                        value height_v) {
  CAMLparam3(window_v, width_v, height_v);
  CAMLlocal1(pixels_v);
  doomport_sdl_window *handle = window_of_value(window_v);
  int width = Int_val(width_v);
  int height = Int_val(height_v);
  if (width <= 0 || height <= 0) {
    caml_failwith("read_pixels dimensions must be positive");
  }
  pixels_v = caml_alloc_string(width * height * 4);
  if (SDL_RenderReadPixels(handle->renderer, NULL, SDL_PIXELFORMAT_RGBA32,
                           Bytes_val(pixels_v), width * 4) != 0) {
    caml_failwith(SDL_GetError());
  }
  CAMLreturn(pixels_v);
}

CAMLprim value doomport_sdl_poll_event(value unit_v) {
  CAMLparam1(unit_v);
  SDL_Event event;
  while (SDL_PollEvent(&event)) {
    if (event.type == SDL_QUIT) {
      CAMLreturn(Val_int(1));
    }
    if (event.type == SDL_KEYDOWN && event.key.keysym.sym == SDLK_ESCAPE) {
      CAMLreturn(Val_int(2));
    }
  }
  CAMLreturn(Val_int(0));
}

CAMLprim value doomport_sdl_key_mask(value unit_v) {
  CAMLparam1(unit_v);
  (void)unit_v;
  SDL_PumpEvents();
  const Uint8 *keys = SDL_GetKeyboardState(NULL);
  Uint32 buttons = SDL_GetMouseState(NULL, NULL);
  int mask = 0;
  if (keys[SDL_SCANCODE_W] || keys[SDL_SCANCODE_UP]) {
    mask |= 1;
  }
  if (keys[SDL_SCANCODE_S] || keys[SDL_SCANCODE_DOWN]) {
    mask |= 2;
  }
  if (keys[SDL_SCANCODE_A]) {
    mask |= 4;
  }
  if (keys[SDL_SCANCODE_D]) {
    mask |= 8;
  }
  if (keys[SDL_SCANCODE_LEFT]) {
    mask |= 16;
  }
  if (keys[SDL_SCANCODE_RIGHT]) {
    mask |= 32;
  }
  if (keys[SDL_SCANCODE_E] || keys[SDL_SCANCODE_SPACE] ||
      (buttons & SDL_BUTTON(SDL_BUTTON_RIGHT))) {
    mask |= 64;
  }
  if (keys[SDL_SCANCODE_LCTRL] || keys[SDL_SCANCODE_RCTRL] ||
      (buttons & SDL_BUTTON(SDL_BUTTON_LEFT))) {
    mask |= 128;
  }
  if (keys[SDL_SCANCODE_LSHIFT] || keys[SDL_SCANCODE_RSHIFT]) {
    mask |= 256;
  }
  if (keys[SDL_SCANCODE_1]) {
    mask |= 512;
  }
  if (keys[SDL_SCANCODE_2]) {
    mask |= 1024;
  }
  if (keys[SDL_SCANCODE_3]) {
    mask |= 2048;
  }
  if (keys[SDL_SCANCODE_4]) {
    mask |= 4096;
  }
  if (keys[SDL_SCANCODE_5]) {
    mask |= 8192;
  }
  if (keys[SDL_SCANCODE_6]) {
    mask |= 16384;
  }
  if (keys[SDL_SCANCODE_7]) {
    mask |= 32768;
  }
  CAMLreturn(Val_int(mask));
}

CAMLprim value doomport_sdl_mouse_delta_x(value unit_v) {
  CAMLparam1(unit_v);
  (void)unit_v;
  SDL_PumpEvents();
  int x = 0;
  int y = 0;
  SDL_GetRelativeMouseState(&x, &y);
  CAMLreturn(Val_int(x));
}

CAMLprim value doomport_sdl_set_relative_mouse(value enabled_v) {
  CAMLparam1(enabled_v);
  SDL_bool enabled = Bool_val(enabled_v) ? SDL_TRUE : SDL_FALSE;
  if (SDL_SetRelativeMouseMode(enabled) != 0 && enabled) {
    caml_failwith(SDL_GetError());
  }
  CAMLreturn(Val_unit);
}

CAMLprim value doomport_sdl_delay(value ms_v) {
  CAMLparam1(ms_v);
  SDL_Delay((Uint32)Int_val(ms_v));
  CAMLreturn(Val_unit);
}

CAMLprim value doomport_sdl_destroy(value window_v) {
  CAMLparam1(window_v);
  doomport_sdl_window *handle = window_of_value(window_v);
  if (handle) {
    if (handle->renderer) {
      SDL_DestroyRenderer(handle->renderer);
    }
    if (handle->window) {
      SDL_DestroyWindow(handle->window);
    }
    free(handle);
  }
  SDL_Quit();
  CAMLreturn(Val_unit);
}
