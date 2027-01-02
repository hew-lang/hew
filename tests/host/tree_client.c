/* Passes a tree that one component makes to another, as their headers allow. */
#define _GNU_SOURCE
#include "hew_host.h"
#include <dlfcn.h>
#include <inttypes.h>
#include <stdio.h>

typedef struct HewOwned_Items HewOwned_Items;

int main(int argc, char **argv) {
  if (argc != 3)
    return 2;
  void *maker = dlopen(argv[1], RTLD_NOW | RTLD_LOCAL);
  void *reader = dlopen(argv[2], RTLD_NOW | RTLD_LOCAL);
  if (!maker || !reader) {
    fprintf(stderr, "%s\n", dlerror());
    return 2;
  }
  int32_t (*make)(HewOwned_Items **, HewError **);
  int32_t (*count)(HewOwned_Items **, int64_t *, HewError **);
  *(void **)&make = dlsym(maker, "tree_make");
  *(void **)&count = dlsym(reader, "tree_count");
  HewRuntime *runtime = hew_runtime_new();
  HewOwned_Items *items = NULL;
  HewError *error = NULL;
  int64_t total = 0;
  if (!runtime || make(&items, &error) || count(&items, &total, &error))
    return 1;
  hew_runtime_release(runtime);
  printf("%" PRId64 "\n", total);
  return 0;
}
