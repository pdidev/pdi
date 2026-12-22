# Kokkos plugin

Shares `Kokkos::View` with PDI without copying their content.

PDI keeps a reference to the view (not a copy of its data); other plugins, such as Decl'HDF5, access
the memory of the view as a plain array.

## Usage

Load the plugin and declare the data as a `kokkos_view`, `subtype` and `rank` are optional and checked
against the view that is shared:

```yaml
data:
  temperature: { type: kokkos_view, subtype: double, rank: 2 }
plugins:
  kokkos:
  decl_hdf5:
    file: temperature.h5
    on_event: write
    write: [ temperature ]
```

Share the view from the application (C++20, Kokkos 5 or later):

```cpp
#include <pdi/kokkos.h>

Kokkos::View<double**, Kokkos::LayoutRight> temperature("temperature", ny, nx);
// ...
{
	auto shared = PDI::kokkos::share("temperature", temperature, PDI_OUT); // as PDI_share
	PDI_event("write");
} // the view is given back, as PDI_reclaim
PDI::kokkos::expose("temperature", temperature, PDI_OUT); // as PDI_expose
```

CMake: `find_package(PDI REQUIRED COMPONENTS C kokkos)` and link to `PDI::PDI_kokkos`.

## Limits

- Only `LayoutRight` views (any layout for views of rank 0 and 1) of fixed size integers, `bool`, `float` and `double`.
- Padded views and subviews that are `LayoutRight` are shared as they are.
- Views in memory that the host can not access (GPU memory) are copied to a host mirror before they are shared,
  and back to the view after a share with write access (`PDI_IN`). Views in host accessible memory are never copied.
- Views of const elements can only be shared with `PDI_OUT`.
- Metadata are copied when they are reclaimed, as always.
- `PDI_finalize()` must be called before `Kokkos::finalize()` as PDI can hold views (metadata).
- Do not use `PDI_release` with views.

## Design

The plugin adds the `kokkos_view` datatype: the buffer shared by the application is a small handle (`View_handle`) with
a pointer to the operations on the view (implemented in `pdi/kokkos.h`, in the application) and a copy of the view.
When this handle is shared, PDI replaces it by the array it gives access to (`Datatype::unwrap_on_share`), in the same
buffer: the view stays alive as long as plugins reference its content. Neither PDI nor the plugin use Kokkos.
