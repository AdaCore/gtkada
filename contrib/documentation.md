
# TOML override schema for the GtkAda binding generator

The GtkAda bindings under `src/generated/` are produced by
`contrib/binding.py`, which merges two sources of truth:

* the `.gir` files under [contrib](.) (one per GObject-introspection
  namespace: GLib, GObject, Gtk, Gdk, GdkPixbuf, Pango, Gio), which describe what
  the C library exposes; and
* per-package `.toml` override files under
  [packages/](binding/packages), which describe what the
  Ada surface should look like.

This document is the reference for those `.toml` files. For an
architectural overview of the generator pipeline see the module
docstring at the top of [`binding.py`](binding.py).


## Table of contents

1. [Pipeline at a glance](#pipeline-at-a-glance)
2. [Enabling a type for binding](#enabling-a-type-for-binding)
3. [Adding or refining a binding](#adding-or-refining-a-binding)
4. [Package-level attributes](#package-level-attributes)
5. [`[doc]` — package documentation](#doc--package-documentation)
6. [`[[parameter]]` — default parameter overrides](#parameter--default-parameter-overrides)
7. [`[[method]]` / `[[function]]` / `[[callback]]` / `[[virtual_method]]`](#method--function--callback--virtual_method--subprogram-overrides)
    1. [`[[method.parameter]]` — per-parameter overrides](#methodparameter--per-parameter-overrides)
    2. [`[method.doc]` — per-method documentation](#methoddoc--per-method-documentation)
8. [Type declarations injected into the package](#type-declarations-injected-into-the-package)
9. [`[extra]` — verbatim Ada/C injections](#extra--verbatim-adac-injections)
10. [Overriding GObject virtual methods (custom widgets)](#overriding-gobject-virtual-methods-custom-widgets)

## Pipeline at a glance

```
contrib/*.gir            ┐                ┌─► src/generated/tmp.ada ──gnatchop──► src/generated/*.ad{s,b}
contrib/binding/packages ┴── binding.py ──┤
                                          └─► src/misc_generated.c
```

To regenerate the bindings:

```sh
make generate
```

That target erases `src/generated/*.ad?`, runs `binding.py` over the
GIR files and the TOML directory, then runs `gnatchop` to split the
concatenated `tmp.ada` into one spec and one body per Ada package. The
companion C file holds the small amount of glue needed to wire Ada
virtual-method handlers into the GObject vtables.

The C type determines the imported ABI even when GIR gives two types the
same introspection name. In particular, `gboolean` and `_Bool` both expose
Ada `Boolean`, but the former uses `Glib.Gboolean` (a C `int`) and the
latter uses `Interfaces.C.C_bool` (C99 `_Bool`) in C profiles.
Keep that distinction in type mappings and overrides: reading a `_Bool`
result as an integer can mistake unspecified upper register bits for true.

## Enabling a type for binding

The set of types that participate in code generation lives in
[`contrib/data.py`](data.py):

* `interfaces` — GIR names of `<interface>` nodes; each gets its own
  Ada package.
* `binding` — C type names of `<class>`, `<record>`, `<union>` and
  boxed types.

A name prefixed with `--` is *not* bound — strip the dashes to opt
in (or add a new entry for a type that is not yet listed). Once a
name appears in one of these lists `binding.py` emits a default Ada
package; you can leave it at that, or refine the surface with a
per-package `.toml`.

## Adding or refining a binding

A package file describes how to bind one Ada package: it picks the
Ada name, overrides the parent type, renames or hides methods,
declares extra Ada types and constants to inject into the package,
and so on. The **filename stem is the C type name** that anchors the
package (e.g. `GtkButton.toml` binds `GtkButton`, `GIO.toml` binds
`GIO`). All keys in the file therefore live at the top level — there
is no wrapping table.

```toml
# GtkButton.toml — the filename gives the anchoring C type.
[doc]
screenshot = "gtk-button"
group      = "Buttons and Toggles"

[[method]]
id  = "gtk_button_new_with_label"
ada = "Gtk_New"
```

Typical workflow:

1. Make sure the GIR name (for interfaces) or C type (for everything
   else) is enabled in `contrib/data.py`.
2. Create `contrib/binding/packages/<CType>.toml`. Start empty — the
   generator already does a reasonable job by default.
3. Run `make generate` and inspect `src/generated/<package>.ads`.
4. For each problem in the generated output, add an entry to the
   TOML and regenerate. The common cases are below.

### Recognising what needs an override

When `binding.py` cannot map a GIR construct it falls back to a
synthetic identifier rather than failing. Those identifiers are the
flags pointing at the spot that needs an override:

| Symptom in the generated `.ads`                          | Likely fix                                              |
|----------------------------------------------------------|---------------------------------------------------------|
| `array_of_<Type>` references with no matching definition | declare the array with [`[[extra.type]]`](#extratype--map-a-c-type-to-an-ada-type), and the element type with [`[[record]]`](#record) if missing |
| Reference to an unknown record/struct type               | bind it with [`[[record]]`](#record)                    |
| Reference to an unknown enum/bitfield                    | bind it with [`[[enum]]`](#enum)                        |
| A signal callback parameter typed with a package name (e.g. `Gdk.Clipboard` instead of `Gdk.Clipboard.Gdk_Clipboard_Record'Class`) | signal parameters are matched by their GIR name, which needs an entry in `naming.girname_to_ctype` in [`data.py`](data.py) (e.g. `"Gdk.Clipboard": "GdkClipboard"`) |
| A method using a callback type that does not exist       | inject the access-to-subprogram via [`[[extra.spec]]`](#extraspec--code-injected-into-the-spec) and reference it from a [`[[method.parameter]]`](#methodparameter--per-parameter-overrides) `type` override |
| A method that cannot be expressed in Ada at all          | suppress it with `bind = false` and re-expose it through `[extra]` |
| A `printf`-style method missing entirely, with `No binding for <name>: varargs` on the generator's output | recover it with a `varargs` parameter defaulting to a trailing NULL — see [Recovering a varargs subprogram](#recovering-a-varargs-subprogram) |
| A method whose type would make two packages with each other | break the cycle with a [`limited with`](#extrawith_spec--extra-with-clauses-in-the-spec) in one spec plus a plain `with` in its body |

Signal handler types are named `Cb_<Self>_<Params>_<Return>`, and shared by
every signal of a package with the same profile. A nullable parameter (GIR
`nullable="1"` or `allow-none="1"`) has `_Or_Null` appended to its type in
that name, as in `Cb_Gtk_List_Box_Gtk_List_Box_Row_Or_Null_Void`, so that two
signals differing only in nullability, such as `Gtk.List_Box`'s
`row-activated` and `row-selected`, get distinct handler types: `access`
for the nullable parameter, `not null access` for the other.

Both typed and GObject-slot signal marshallers contain callback exceptions
and report them through `Gtkada.Bindings.Process_Exception`. A return-valued
callback is assigned to its result in the marshaller's statements, not in
the result's initializer, which the marshaller's handler would not cover.
On failure, the return `GValue` is reset to its type's default before
reporting the exception: `False` for Boolean results, zero for flags such as
`Gdk.Drag.Drag_Action`, and null for object results. No uninitialized Ada
result is passed back to C. The reset matters for signals without an
accumulator, such as `Gtk.Paned`'s action signals, whose handlers all write
the same return value: without it, a raising handler would leave an earlier
handler's result in place. With an accumulator, GLib resets the value
between handlers itself.

Keep a signal's generic GObject argument when its concrete type depends on
the caller. For example, `GtkSignalListItemFactory`'s four lifecycle
signals can receive `GtkListItem`, `GtkColumnViewCell`, or
`GtkColumnViewRow` objects. Narrowing them to `GtkListItem*` in an override
would make the marshaller reject column-view rows before invoking the Ada
handler. Let the handler convert the GObject to its factory's item type.

For an input signal array whose GIR `length` names a separate parameter,
select a C-compatible, integer-indexed Ada array with a `type` override.
The generated marshaller views the borrowed C storage with bounds
`1 .. length`. Its component representation must match C directly, as
`Glib.GFile.GFile_Array` does for an array of interface pointers; an array
of Ada GObject wrappers would require element-by-element conversion.
Hide the redundant length from the callback with `ada = ""`. The
marshaller still reads that length and preserves the original GValue
indices of subsequent arguments. `GApplication.toml`'s `::open` override
is the worked example. The array and its elements remain owned by the
signal emitter; the marshaller neither initializes nor frees them.

When in doubt, look for a similar pattern in an existing TOML — many
of the recipes you will need are already present in
[`contrib/binding/packages/`](packages/). The legacy gtk3 overrides
under [`packages/gtk3/`](packages/gtk3/) are *not* loaded by the
generator but are kept around as a quarry: when a widget that
existed in gtk3 needs the same adjustment in gtk4, copy the
relevant fragments over and adapt them to the current schema (in
particular, the top-level wrapping table used in gtk3 TOMLs is no
longer required).

> **Bind cleanly to what gtk4 exposes.** When a gtk3 widget has been
> reshaped or folded into another in gtk4 (for example `GtkHPaned` and
> `GtkVPaned`, which gtk4 replaces with an orientation parameter on
> `GtkPaned`), bind only the gtk4 surface. Do not add Ada
> subtype/constructor shims to preserve the gtk3 Ada API. Source-level
> compatibility with gtk3 is a non-goal.

Not every problem shows up in the generated `.ads`; some only surface
at build time. One recurring case:

| Symptom at build time                              | Likely fix                                                                                                                       |
|----------------------------------------------------|----------------------------------------------------------------------------------------------------------------------------------|
| `"Unchecked_To_<Enum>" is undefined`               | The enum is used as a signal-callback parameter and needs an instantiation in the hand-maintained `src/gtk-arguments.ads`: `Unsafe_Enum_Nth` for an enumeration, `Unsafe_Flags_Nth` for a bitfield (see [`[[enum]]`](#enum)). |

## Conventions used below

* A name in **bold** is a top-level key in the file (e.g. `bindtype`).
* A `[<table>]` heading is a *table*, expected at most once.
* A `[[<table>]]` heading is an *array of tables*, repeatable.
* "Default" is what the generator does when the key is missing.

## Package-level attributes

These keys sit at the top level of the file.

| Key | Type | Meaning | Default |
| ---------------- | -------- | --------------------------------------------------------------------------------------------------------------- | --------- |
| `bindtype` | bool | When `false`, no Ada type is emitted; only the methods are bound (useful for namespace-only packages). | `true` |
| `ada_access_root` | bool | When `true`, emit subtype access type from namespace package instead of declaring a new access type in the class package. | `false` |
| `ada_elaborate_body` | bool | When `true`, emit `pragma Elaborate_Body;` in the package spec. | `false` |
| `into` | string | C type of another package; the types and methods of *this* package are merged into the named package. | unset |
| `ada` | string | Override the Ada package name. | derived from the C type |
| `parent` | string | Override the parent type of the widget type emitted by this package (GIR name). | from GIR |
| `obsolescent` | bool | When `true`, the generated package gets `pragma Obsolescent`. | `false` |

```toml
# GtkHButtonBox.toml
into        = "GtkButtonBox"
ada         = "Gtk.Hbutton_Box"
parent      = "GtkButtonBox"
obsolescent = true
```

## `[doc]` — package documentation

A single table holding the Ada-side documentation block for the
package. All keys are optional.

| Key          | Type   | Meaning                                                                |
|--------------|--------|------------------------------------------------------------------------|
| `screenshot` | string | Generates a `<screenshot>...</screenshot>` tag.                        |
| `group`      | string | Generates a `<group>...</group>` tag (used by the documentation tool). |
| `gtkada_demo`| string | Generates a `<gtkada_demo>...</gtkada_demo>` tag (link to a gtkada_demo example).  |
| `see`        | string | Generates a `<see>...</see>` cross-reference.                          |
| `text`       | string | Free-form text. Use `'''...'''` for multi-line paragraphs.             |

```toml
[doc]
screenshot  = "gtk-button"
group       = "Buttons and Toggles"
gtkada_demo = "create_buttons.adb"
```

## `[[parameter]]` — default parameter overrides

An array of *default* parameter overrides applied to every method of
the package. The most common use is to rename the implicit `self`
parameter to a human-friendly Ada name.

| Key       | Type   | Meaning                                                                                  |
|-----------|--------|------------------------------------------------------------------------------------------|
| `name`    | string | **Required.** Lower-cased name of the parameter (or `varargs`).                          |
| `ada`     | string | Ada name to use everywhere this parameter appears.                                       |
| `type`    | string | Override the Ada type.                                                                   |
| `ctype`   | string | Override the C type used in the `pragma Import` wrapper.                                 |
| `direction` | string | One of `"in"`, `"out"`, `"access"`, `"inout"`. See [Parameter modes](#parameter-modes). |

```toml
[[parameter]]
name = "self"
ada  = "Button"
```

## `[[method]]` / `[[function]]` / `[[callback]]` / `[[virtual_method]]` — subprogram overrides

These four arrays use **the same schema**; they only differ in which
GIR node is matched.

* `[[method]]` — match a `<method>`. Also, it can be used to override the
body of generated `Internal_...` methods that call callbacks.
* `[[function]]` — match a namespace-level `<function>` or a type's
  `<constructor>` by C identifier and add it to the current Ada package.
  This also exposes constructors of types declared through `[[record]]`,
  whose methods are not otherwise generated (see `GOptionContext.toml`).
* `[[callback]]` — match a `<callback>` referenced as a parameter.
* `[[virtual_method]]` — match a `<virtual-method>`. For
  interfaces every virtual method is bound by default; for other
  classes none is bound. Use `bind = false` (or `true`) to override.
  The special `id = "*"` sets the default for *every* virtual method
  of the package, so a single entry suppresses a whole vtable that no
  Ada program would implement (see `GFile.toml`, `GtkBuildable.toml`).
  An entry naming a specific method always wins over `"*"`, whatever
  the order in the file.

| Key                  | Type   | Meaning                                                                                                                                                    |
|----------------------|--------|------------------------------------------------------------------------------------------------------------------------------------------------------------|
| `id`                 | string | **Required.** The C identifier of the method. For signals use `"::signal-name"`. For fields (which are not bound by default) use `gtkada_<ctype>_get_<field>` and `gtkada_<ctype>_set_<field>`. |
| `ada`                | string | Override the Ada subprogram name.                                                                                                                          |
| `bind`               | bool   | When `false`, suppress the binding for this method (or, for inherited interface methods, suppress the inherited copy).                                     |
| `obsolescent`        | bool   | When `true`, the generated subprogram gets `pragma Obsolescent`.                                                                                            |
| `transfer_ownership` | string | `"full"` if the caller owns the return value and its elements; `"container"` if only the container must be freed; `"none"` if the C library owns it.             |
| `return_as_param`    | string | Replace the function's return value with an `out` parameter of this name.                    |
| `return`             | string | Override the C type of the return value. Use `"void"` to turn a function into a procedure. To override the GIR's `@return` documentation use `[method.doc]` `extend` block (see `GtkListItem.toml`). |
| `default_return`     | string | Default return value |
| `classwide`          | bool   | When `true`, declare the subprogram class-wide rather than as a primitive operation.                                                                        |
| `polymorphic`        | bool   | When `true`, this GObject constructor may return a subtype of its class; see [Polymorphic constructors](#polymorphic-constructors).                         |
| `body`               | string | Hand-written body inserted after the `is` keyword (use `'''...'''`). Use `%(auto)s` inside the string to splice the automatic body in.                       |
| `convention`         | string | Override the calling convention (e.g. `"C"`).                                                                                                              |

```toml
[[method]]
id     = "gtk_button_new_with_label"
ada    = "Gtk_New"

[[method]]
id   = "gtk_button_new"
bind = false

[[method]]
id = "Internal_Gdbus_Message_Filter_Function"
body='''
   Func (Get_User_Data (Source_Object, Stub_GObject), Res);
'''
```

A `return` override is also the cure for a GIR that declares a
`GObject`-returning accessor with `c:type="gpointer"`: the generator
honours the `c:type` and emits a `System.Address` that no caller can use
without an `Unchecked_Conversion`. `Gtk.List_Item.Get_Item` and its
three cousins are the worked precedent.

```toml
[[method]]
id     = "gtk_list_item_get_item"
return = "GObject*"

[method.doc]
extend = true
text   = "@return The item displayed"
```

For a borrowed `const GValue*` return, use
`return = "Glib.Values.GValue_Const_Access"`, as in `GdkClipboard.toml` and
`GdkDrop.toml`. `GValue` itself is a record, so using it as the imported
return type would select the wrong C calling convention. The named
access-to-constant type also avoids the accessibility check that a local
anonymous access variable would trigger when an error wrapper returns it.
The caller must respect the borrowed value's lifetime and must not unset
or free it.

For an owned record pointer that the caller must release explicitly,
declare a named access type with `[[extra.type]]` and select it for the
allocator's return and the release operation's input. `GdkRGBA.toml`
uses `Gdk_RGBA_Access` for `Copy` and `Free`, while its `Copy` body
passes a record input through `access constant Gdk_RGBA`. This preserves
the allocation's identity; importing the return as a record would lose
the pointer and use the wrong C return convention. Ordinary record-valued
accessors can keep their existing mappings.

### Polymorphic constructors

A GObject constructor normally allocates a record of its own Ada type,
then calls C and attaches the result to it. The Ada tag is therefore
fixed before C has run. That is wrong for a constructor that may return
a subtype of its class: `gtk_shortcut_trigger_parse_string` returns a
`GtkAlternativeTrigger` for `"_U|<Shift>u"`, but its Ada object would
still be a plain `Gtk_Shortcut_Trigger_Record`, and converting it to
`Gtk_Alternative_Trigger` would raise `Constraint_Error`.

Mark such constructors with `polymorphic = true`:

```toml
[[method]]
id          = "gtk_shortcut_trigger_parse_string"
ada         = "Gtk_New"
polymorphic = true
```

Their `Gtk_New` procedure and function then call C first, and convert the
result through `Glib.Object.Get_User_Data`, like ordinary GObject-valued
functions. The Ada object gets the type registered for the C object's
GType, an existing Ada object is reused, and a null C result gives null.
The registration for a subtype happens when its package is elaborated.

A polymorphic constructor has no `Initialize`. `Initialize` attaches the
C result to a record that the caller already allocated, so it cannot give
that record the tag of a subtype. Worse, the C result may be a singleton:
`"never"` gives GTK's `GtkNeverTrigger`. If the singleton already has an
Ada object, attaching it to the caller's record frees that object and
leaves its handles dangling. If it has none yet, the caller's record
becomes its Ada object for good, and `Gtk.Never_Trigger.Get` raises
`Constraint_Error`.

Only GObject constructors can be polymorphic; the generator rejects the
key on a constructor of a boxed type, a render node or an expression.

### `[[method.parameter]]` — per-parameter overrides

Repeat as needed *inside* a method/function/callback/virtual_method
entry, in addition to the package-level defaults from
`[[parameter]]`.

| Key          | Type   | Meaning                                                                                                                                |
|--------------|--------|----------------------------------------------------------------------------------------------------------------------------------------|
| `name`       | string | **Required.** Lower-cased GIR name (use `varargs` to replace the varargs parameter).                                                  |
| `ada`        | string | Override the Ada name. An empty string means *omit* the parameter from the Ada profile (it is still passed to C, with its default).   |
| `type`       | string | Override the Ada type. The value is passed to C unchanged unless it is `Glib.Object.GObject`, in which case it is treated as a GObject. |
| `ctype`      | string | Override the C type.                                                                                                                  |
| `default`    | string | Default value (Ada syntax).                                                                                                            |
| `direction`  | string | `"in"`, `"out"`, `"access"` or `"inout"`. See [Parameter modes](#parameter-modes).                                                     |
| `allow_none` | string | `"1"` if the C side accepts a NULL value; an empty Ada string is then mapped to the null pointer.                                     |
| `caller_allocates` | string | `"1"` if the caller is responsible for allocating the value.                                                                    |
| `transfer_ownership` | string | `"full"` if the callee takes ownership.                                                                                       |

```toml
[[method.parameter]]
name       = "label"
default    = "\"\""
allow_none = "1"
```

Callback formals remain nullable by default: the GIR often omits
`allow-none` even when null is valid (for example, to clear a default sort
function). An explicit `allow-none="0"` in the GIR or a per-method
`allow_none = "0"` override excludes null, as for
`gdk_clipboard_read_async`: the generated formal is
`Callback : not null Gasync_Ready_Callback`, so a null value raises
`Constraint_Error` before calling C. Nullable callbacks retain the
branch that forwards a null callback and user-data pointer to C.

For a required callback with no GIR nullability annotation, also set
`allow_none = "0"` explicitly, as for `gtk_expression_watch`'s `notify`.
This excludes null in both the ordinary and generic user-data formals
and omits their null-forwarding branches.

Generic user-data wrappers follow the callback's GIR scope. With no C
destroy-notify hook, a `scope="call"` closure is released after the C call,
while a `scope="async"` closure remains alive until the completion callback
returns. Cancellation still delivers that completion callback. If C provides
a destroy-notify hook, that hook releases the closure instead. Passing a null
callback creates no closure and does not call the generic's `Destroy` hook.

The callback's GIR `destroy` attribute identifies the C destroy-notify
parameter by its zero-based index, excluding the instance parameter. The
generator uses this annotation before falling back to conventional parameter
names for unannotated APIs. The Ada wrappers hide that parameter: the generic
user-data form supplies its own notifier to call `Destroy` on the stored Ada
value and free the private closure; the ordinary form passes no notifier for
its borrowed callback address. For example, `Glib.Cancellable.Connect` takes
only the cancellable and callback, while `Connect_User_Data.Connect` adds the
Ada data and uses the generic `Destroy` for cleanup on disconnection,
finalization, or immediate dispatch on an already-cancelled object.

### Recovering a varargs subprogram

The generator drops any subprogram with a `...` parameter: Ada has no
way to build a C variadic call. A `printf`-style entry point can still
be recovered when the only argument ever needed is the format string
itself, by naming the variadic tail `varargs` and giving it a type and a
default that amount to a trailing `NULL`:

```toml
[[method]]
id = "gtk_message_dialog_new"

[[method.parameter]]
name    = "message_format"
ada     = "message"
default = "\"\""

[[method.parameter]]
name    = "varargs"
ada     = ""
ctype   = "gpointer"
default = "System.Null_Address"
```

The empty `ada` omits the tail from the Ada profile while still passing
its default to C, so the import is `(…, message, NULL)` and the message
is used as-is. The catch is that it remains a *format* string: a caller
writing `"50% done"` hands `printf` a conversion with no argument
behind it. Say so in the subprogram's `[method.doc]`, as
`GtkMessageDialog.toml` does.

### Parameter modes

`direction` selects the Ada mode of the parameter, for procedures and
functions alike — Ada 2012 allows a function to have `out` and
`in out` parameters, so there is no longer any reason to expose a C
output as a pointer:

| `direction` | Ada mode | C profile |
|-------------|----------|-----------|
| `"in"` (default) | `in`      | by copy, or `access` when the Ada type is a pointer |
| `"out"`     | `out`     | `T *` (RM B.3)                                      |
| `"inout"`   | `in out`  | `T *` (RM B.3)                                      |
| `"access"`  | `access`  | `T *`                                               |

Without a `direction` the mode comes from the GIR. A parameter with no
`direction` there is an input, except that an Ada type which is itself a
pointer is passed `in out` so the wrapper can copy the value back; write
`direction = "in"` for a C input that merely happens to be a pointer,
such as the `GParamSpec *` of `gtk_builder_value_from_string`.

#### Optional outputs

An output that the C side documents as optional — GIR `optional="1"`,
meaning C accepts `NULL` for it — is generated as `access T := null`
rather than `out T`, so that an Ada caller can decline it in the same
way. This is automatic for **functions**; procedures keep `out`, since
they have carried that profile since before Ada 2012 and changing them
would break existing callers for no gain.

An `access` parameter is a pointer to the caller's own variable, so the
body hands it to C as it is — no local copy, and the null the caller
passed reaches C unchanged. That is what makes declining an output mean
in Ada what C says it means: C computes nothing, and a `transfer-full`
result the caller never asked for is never leaked.

```ada
      function Internal
         (Self  : System.Address;
          Size  : access Gsize;
          Flags : access Guint32) return Glib.Gboolean;
      pragma Import (C, Internal, "g_resource_get_info");
   begin
      Tmp_Return := Internal (Get_Object (Self), Size, Flags);
```

Only when the Ada and the C type differ — an object or a boxed type,
which C sees as an address — is a temporary unavoidable. Its address is
then given to C only when the caller did ask for the output, and the
conversion back is guarded likewise; the temporary starts out null, as C
need not write it at all (a function returning `False`, typically):

```ada
      Tmp_Path : aliased System.Address := System.Null_Address;
      Acc_Path : constant access System.Address :=
        (if Path /= null then Tmp_Path'Access else null);
   begin
      Tmp_Return := Internal (Get_Object (Self), Drag_X, Drag_Y, Acc_Path, Pos);
      if Path /= null then
         Path.all := From_Object (Tmp_Path);
      end if;
```

The same reasoning applies to a `Virtual_*` or `Cb_*` handler type,
where the Ada subprogram is the callee and must be able to test the
pointer before writing through it; `contrib/binding/packages/GLoadableIcon.toml`
shows the idiom:

```toml
[[virtual_method]]
id = "load"

[[virtual_method.parameter]]
name = "type"
direction = "access"
```

A scalar string output (`char **`, rather than an array of strings) uses
`Ada.Strings.Unbounded.Unbounded_String`: the C callee chooses its length,
so assigning it into a fixed-length `UTF8_String` could raise
`Constraint_Error`. Optional string outputs keep the `access ... := null`
profile. Supply an aliased unbounded string and its `'Access` to receive
one, for example:

```ada
   Content_Type : aliased Ada.Strings.Unbounded.Unbounded_String;
   --  ...
   Stream := Texture.Load (32, Content_Type'Access, null, Error);
```

The wrapper copies a null C result as an empty unbounded string and frees
the C allocation when the output has `transfer-ownership="full"`. Borrowed
strings are copied without being freed. Virtual-method handler profiles
continue to use C-compatible `access Gtkada.Types.Chars_Ptr` outputs.

A `direction` pinned in the TOML always wins over the GIR, which is the
escape hatch for the cases upstream annotates wrongly. Such a pin should
carry `default = "null"` as well, so that the caller can leave the
parameter out entirely:

```toml
[[method]]
id = "g_variant_dup_string"

[[method.parameter]]
name = "length"
direction = "access"
default = "null"
```

Null-terminated C string arrays map to `GNAT.Strings.String_List`. A null
array pointer becomes an empty list, even if the GIR omits its nullable
annotation. Borrowed arrays are copied without freeing the C strings or
array; full-transfer arrays are copied and freed. Container-transfer arrays
are copied, then only the C pointer array is freed with `g_free`; the element
strings stay with their C owner. This is how `Glib.Variant.Get_Strv`,
`Get_Objv`, and `Get_Bytestring_Array` return independent Ada strings without
invalidating the variant. In all three cases the caller must free each
returned Ada string with `GNAT.Strings.Free`.

#### Nullable instance parameters

A handful of C functions accept `NULL` as their *instance* argument and
document what they do with it — `pango_font_get_font_map (NULL)` returns
`NULL`, `g_application_set_default (NULL)` unsets the default
application. The GIR says so with `allow-none="1"` on the
`<instance-parameter>`, and the generator follows it: `Self` is declared
`access T_Record'Class` rather than `not null access T_Record`, and the
body converts it with `Get_Object_Or_Null` instead of `Get_Object`.

The `'Class` is not cosmetic. A controlling operand of a dispatching
call may not be null (RM 3.9.2(16)), so a primitive operation could
never be handed the very null value it accepts; declaring the
subprogram class-wide takes it out of the dispatching set and lets the
null through. Prefix notation still works, and so do calls on derived
types.

As for any other parameter, `allow_none` on the `self`
`[[method.parameter]]` overrides the GIR either way.

#### Transfer of ownership on input

An Ada `UTF8_String` has no C representation, so the body allocates a
`Chars_Ptr` copy for the call and frees it afterwards. When the
parameter is `transfer_ownership = "full"`, though, the callee keeps
the pointer and frees it in its own time: the generated body then hands
its allocation over and emits no `Free` at all. Freeing it would leave
C holding a dangling pointer — a use-after-free on the next read, and a
double free when the owner is finally destroyed.

`gtk_string_list_take` is the canonical case, and its body is bare on
purpose:

```ada
      Tmp_String : Gtkada.Types.Chars_Ptr := New_String (String);
   begin
      Internal (Get_Object (Self), Tmp_String);
   end Take;
```

This follows the GIR, so nothing needs writing in the TOML unless
upstream annotates the parameter wrongly. For a *tagged* parameter — a
GObject rather than a string — `transfer_ownership = "full"` instead
makes the body `Adjust` the reference count before the call, since the
Ada side keeps its own reference to the object.

### `[method.doc]` — per-method documentation

A single table per method.

| Key      | Type   | Meaning                                                                          |
|----------|--------|----------------------------------------------------------------------------------|
| `extend` | bool   | When `true`, append `text` to the documentation extracted from the GIR file.    |
| `text`   | string | Documentation paragraphs. `\n` forces a newline, blank lines start new paragraphs. |

## Type declarations injected into the package

These arrays let a TOML file declare additional Ada types (enums,
records, constants, lists) inside the generated package and register
the relevant C-to-Ada naming mappings with the binder.

### `[[enum]]`

Bind a `<enumeration>` or `<bitfield>` as an Ada type inside this
package. The generator also auto-derives naming exceptions for the
members (overrideable in `data.cname_to_adaname`).

| Key          | Type    | Meaning                                                              | Default |
|--------------|---------|----------------------------------------------------------------------|---------|
| `ctype`      | string  | **Required.** C type to bind.                                        |         |
| `ada`        | string  | Override the Ada type name (no package qualifier needed).            | derived |
| `prefix`     | string  | Stripped from each value to compute its Ada identifier.              | `"GTK_"` |
| `asbitfield` | bool    | Force a bitfield representation (modular type) even if GIR says enum. | `false` |
| `ignore`     | string  | Space-separated list of values that must not be bound.               | `""` |
| `properties` | Boolean | Whether to generate property package                                 | True |

```toml
# GtkEnums.toml
[[enum]]
ctype = "GtkIconSize"
asbitfield = true
```

An `<enumeration>` becomes an Ada enumeration type and a `<bitfield>` (or
an enum forced with `asbitfield`) becomes a modular type. That choice
also decides how the type's properties and signal arguments are
transferred, because GObject represents the two differently: an enum
value is a `gint`, a flags value a `guint`.

* `properties = true` instantiates
  `Generic_Internal_Discrete_Property` for an enumeration and
  `Generic_Internal_Flags_Property` for a bitfield. The former reads and
  writes through the `gulong` helpers in `misc.c`, the latter through the
  `guint` ones, which is what `g_object_get` lcopies a flags property
  into.
* A signal argument needs the matching extractor in
  `src/gtk-arguments.ads`: `Glib.Values.Unsafe_Enum_Nth` for an
  enumeration, `Glib.Values.Unsafe_Flags_Nth` for a bitfield. Getting
  this wrong is not a compile error — `Unsafe_Enum_Nth` on a flags
  `GValue` calls `g_value_get_int`, which returns 0 and logs a GLib
  critical.

### `[[constant]]`

Bind every namespace `<constant>` whose C name matches `prefix_regexp`,
stripping `prefix` to compute the Ada identifier.

| Key             | Type   | Meaning                                              |
|-----------------|--------|------------------------------------------------------|
| `prefix_regexp` | string | Python regex matching the C name.                    |
| `prefix`        | string | Stripped from the C name to compute the Ada name.    |

Note that `constants_binding` always emits the value as a *string*
literal (`Name : constant <Type> := "<value>";`), so only constants whose
Ada type is a string type come out right. A numeric namespace constant
such as `GDK_MODIFIER_MASK` would produce
`Modifier_Mask : constant Gint := "469769999";`, which does not compile —
declare those by hand through [`[[extra.spec]]`](#extraspec--code-injected-into-the-spec)
until the generator is taught to quote conditionally.

### `[[property]]`

Match a class `<property>`.

Qualified GIR interface names are registered automatically from the XML
namespace and interface name. Properties without a `c:type`, such as
`GtkDirectoryList:file` with `<type name="Gio.File"/>`, therefore resolve
to the interface's Ada type and use `Glib.Properties.Property_Interface`.
No manual GIR-to-C mapping is needed; explicit mappings in `data.py` take
precedence over the automatic registration.

Opaque `gpointer` and `gconstpointer` properties use
`Glib.Properties.Property_Address`. `Get_Property` returns a
`System.Address`, and `Set_Property` accepts one. Both preserve the pointer
without dereferencing it or taking ownership; the getter uses a
`G_TYPE_POINTER` value.

| Key             | Type   | Meaning                                              |
|-----------------|--------|------------------------------------------------------|
| `id`                 | string | **Required.** The C identifier of the property.|
| `bind`               | bool   | When `false`, suppress the binding for this property.|

### `[[record]]`

Bind a `<record>` (or `<union>`) as an Ada record type.

| Key       | Type   | Meaning                                                       | Default |
|-----------|--------|---------------------------------------------------------------|---------|
| `ctype`   | string | **Required.** C type to bind.                                 |         |
| `ada`     | string | Override the Ada record name.                                 | derived |
| `private` | bool   | Emit the record as a private type.                            | `false` |

#### `[[record.field]]` — per-field type override

| Key       | Type   | Meaning                                            |
|-----------|--------|----------------------------------------------------|
| `name`    | string | **Required.** Field name as it appears in the GIR. |
| `ctype`   | string | Override the C type for the field.                 |
| `type`    | string | Override the Ada type directly (takes precedence over `ctype`).|
| `text`    | string | Hand-written field type representation             |
| `default` | string | Hand-written default value                         |

#### `[[record.union]]` — union discriminant mapping

One entry per value of the discriminant, mapping it to the corresponding
field.

| Key     | Type   | Meaning                                           |
|---------|--------|---------------------------------------------------|
| `value` | string | C enumerator value.                               |
| `field` | string | Name of the field that this value selects.        |

### `[[list]]` and `[[slist]]`

Instantiate `Glib.Glist.Generic_List` (resp. `Glib.GSlist.Generic_SList`)
inside the package, registering a new C type that the rest of the file
can use as a parameter type.

| Key       | Type   | Meaning                                                                                  |
|-----------|--------|------------------------------------------------------------------------------------------|
| `ada`     | string | Ada name for the list type.                                                              |
| `ctype`   | string | C type of the element contained in the list (a `List` / `SList` suffix is appended).      |
| `section` | string | Optional section name of the generated package where the instantiation should be emitted. |

The generic needs a `Convert` pair between the element type and
`System.Address`, which the generator writes for you. The shape of those
two functions depends on the element type: a proxy goes through
`Glib.To_Address` / `Glib.To_Proxy`, a boxed type through `From_Object`, a
GObject through `Get_Object` / `Glib.Object.Get_User_Data`, and a bound
*interface* — a type derived from `Glib.Types.GType_Interface`, and hence
from `System.Address` — through a plain type conversion.
`Glib.GFile.Gfile_List` is an example of the last case.

### `[[type]]`

Declare a hand-written Ada type or subtype.

| Key       | Type   | Meaning                                       |
|-----------|--------|-----------------------------------------------|
| `name`    | string | **Required.** Ada name of the type.           |
| `subtype` | bool   | When `true`, emit a `subtype` declaration.    |

## `[extra]` — verbatim Ada/C injections

This is the escape hatch for code that the generator cannot derive
from GIR. Everything declared here is injected into the generated
package verbatim.

| Key    | Type   | Meaning                                                                                                  |
|--------|--------|----------------------------------------------------------------------------------------------------------|
| `body` | string | Code inserted into the package body. Inserted **before** the generated subprograms by default.            |

### `[[extra.with_spec]]` — extra `with` clauses in the spec

| Key       | Type   | Meaning                                    | Default |
|-----------|--------|--------------------------------------------|---------|
| `pkg`     | string | Package to `with`.                         |         |
| `use`     | bool   | Whether to emit a `use` clause too.        | `true`  |
| `limited` | bool   | Whether to prepend `limited` before `with` | `false` |

### `[[extra.with_body]]` — extra `with` clauses in the body

| Key       | Type   | Meaning                                    | Default |
|-----------|--------|--------------------------------------------|---------|
| `pkg`     | string | Package to `with`.                         |         |
| `use`     | bool   | Whether to emit a `use` clause too.        | `true`  |

There is no `limited` key here: a body needs the full view of the
packages it withs.

A `with` requested for the body is dropped as redundant when the spec
already has a **full** `with` for the same package. A `limited with` in
the spec does not make it redundant: the limited view only provides an
incomplete type, so a body that dereferences it needs its own `with`.
That pairing — `limited with` in the spec, plain `with` in the body — is
how a mutual dependency between two generated packages is broken:

```toml
[[extra.with_spec]]
pkg = "Glib.App_Launch_Context"
limited = true

[[extra.with_body]]
pkg = "Glib.App_Launch_Context"
```

A `bind = false` whose comment blames a "circular dependency" predates
that support, and is usually curable by this recipe: work out which of
the two packages the other one already withs, and give the *other* one a
`limited with` on it. Try it before assuming the method cannot be bound.

### `[[extra.spec]]` — code injected into the spec

| Key       | Type   | Meaning                                          | Default |
|-----------|--------|--------------------------------------------------|---------|
| `text`    | string | Code to insert.                                  |         |
| `private` | bool   | Append to the private part rather than visible.  | `false` |
| `before`  | string | Optional. Type name before which this one should be placed |         |
| `format`  | bool   | Format the code                                  | `true`  |

### `[[extra.type]]` — map a C type to an Ada type

Lets you declare ad-hoc Ada types that the generator can refer to as
return / parameter / field types. The mapping is also registered in
the naming table.

| Key     | Type   | Meaning                                                                |
|---------|--------|------------------------------------------------------------------------|
| `ctype` | string | **Required.** C type name.                                             |
| `ada`   | string | Ada type name.                                                          |
| `override` | bool | Replace an existing type mapping; defaults to `false`.                |
| `text`  | string | Optional Ada type declaration, placed after generated types but before subprograms. |
| `link`  | string | Optional. Type name after which this one should be placed                        |

### `[[extra.gir_element]]` — splice raw GIR XML

| Key   | Type   | Meaning                                                                       |
|-------|--------|-------------------------------------------------------------------------------|
| `xml` | string | XML element matching what would have appeared in the GIR file. Used to add a method or other GIR construct that the actual .gir does not expose. |

A package-local `<gir:callback>` with the same `c:type` as a callback
parameter takes precedence over the namespace's callback definition.
Use this for untyped callbacks such as `GCallback`, whose C signature
depends on the context. Declare every C argument in ABI order, including
the signal instance and closure data, then use `[[callback.parameter]]`
with `ada = ""` to hide arguments the Ada callback does not need. Both
the ordinary and generic user-data adapters retain those C arguments.
`GCancellable.toml` provides the `cancelled` signal's two-argument profile
while keeping its existing no-argument Ada callback type.

```toml
# GtkEnums.toml
[extra]
body = '''
    function Convert (S : String) return System.Address is
    begin
       ...
    end Convert;
  '''

[[extra.with_spec]]
pkg = "Glib.Glist"

[[extra.with_body]]
pkg = "Ada.Unchecked_Conversion"
use = false

[[extra.spec]]
text = '''
      function Convert (S : String) return System.Address;
    '''
```

## Overriding GObject virtual methods (custom widgets)

Some classes let you write a subclass in Ada that overrides the C
virtual methods of the parent class. The plumbing is a small amount of
hand-written C glue plus an `[extra]` Ada surface — there is no GIR
construct for it, so it cannot be generated automatically.

`Gtk.Widget` is the worked example. `src/misc.c` defines, through the
`ADA_GTK_OVERRIDE_METHOD` macro, one installer and one parent-chaining
helper per `GtkWidgetClass` vfunc:

* `ada_WIDGET_CLASS_override_<vfunc>` writes a handler pointer into the
  class vtable;
* `ada_inherited_WIDGET_CLASS_<vfunc>` invokes the parent class's
  implementation (so an override can chain up).

`GtkWidget.toml` surfaces these as Ada through the `[extra]` blocks:

* an `[[extra.spec]]` declares the C-convention handler access types
  (`Measure_Handler`, `Size_Allocate_Handler`, ...), the
  `Set_Default_*_Handler` procedures (`pragma Import`ed straight onto
  the `ada_WIDGET_CLASS_override_*` installers), and the `Inherited_*`
  procedure declarations;
* an `[extra]` `body` provides the `Inherited_*` bodies, which `pragma
  Import` the `ada_inherited_WIDGET_CLASS_*` helpers and pass
  `Widget.Get_Object`.

A handler receives the widget as a raw `System.Address`; recover the
Ada object with `Glib.Object.Get_User_Data (Widget, Stub)`. Install the
handlers from the `Class_Init` callback passed to
`Glib.Object.Initialize_Class_Record`. See
`gtkada_demo/create_custom_widget.adb` for a complete example.
