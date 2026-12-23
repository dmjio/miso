// Lets Huawei's emulator render without a GPU. With no window it asks Mesa for
// a surfaceless display, but then for a config without naming a surface type.
// EGL takes that to mean window surfaces, which a surfaceless display has none
// of, so no config matches. This asks again for pbuffer surfaces.
//
//   gcc -shared -fPIC -O2 headless-egl.c -o headless-egl.so -ldl
//
// Preloaded into the emulator (EMULATOR_PRELOAD in conformance-test.sh).
#define _GNU_SOURCE
#include <EGL/egl.h>
#include <dlfcn.h>
#include <string.h>

EGLBoolean eglChooseConfig(EGLDisplay display, const EGLint *attrs, EGLConfig *configs,
                           EGLint size, EGLint *count) {
  static EGLBoolean (*next)(EGLDisplay, const EGLint *, EGLConfig *, EGLint, EGLint *);
  if (!next) *(void **)&next = dlsym(RTLD_NEXT, "eglChooseConfig");
  EGLBoolean ok = next(display, attrs, configs, size, count);
  if (!ok || !count || *count || !attrs) return ok;
  EGLint pbuffer[128] = {EGL_SURFACE_TYPE, EGL_PBUFFER_BIT};
  int n = 2;
  for (; *attrs != EGL_NONE; attrs += 2) {
    if (attrs[0] == EGL_SURFACE_TYPE) continue;
    if (n > 124) return ok;
    pbuffer[n++] = attrs[0];
    pbuffer[n++] = attrs[1];
  }
  pbuffer[n] = EGL_NONE;
  return next(display, pbuffer, configs, size, count);
}
