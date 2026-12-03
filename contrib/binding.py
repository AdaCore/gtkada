#!/usr/bin/env python3

"""Generate Ada bindings for the gtk+ stack from GObject-introspection data.

Overview
--------

This script is the entry point of GtkAda's binding generator. It reads
GObject-introspection ``.gir`` XML files plus a directory of per-package
TOML override files, and emits a single concatenated Ada source file
(``tmp.ada``, later split by ``gnatchop``) and a small ``.c`` companion
file containing hand-rolled C glue used to set the function pointers of
virtual methods.

Inputs (command line):
  * ``--gir-file`` (repeatable): one ``.gir`` per GObject-introspection
    namespace (GLib, GObject, Gtk, Gdk, Pango, Gio).
  * ``--toml-dir``: directory containing per-package override files
    (one ``*.toml`` per Ada package, see ``contrib/binding/README.md``).
  * ``--ada-output``: path to the concatenated Ada output.
  * ``--c-output``: path to the C glue output.

Outputs:
  * One Ada file containing the spec and body of every generated
    package, separated by ``pragma Page;`` boundaries so ``gnatchop``
    can split them.
  * One C file with simple setters and getters for the virtual-method function
    pointers of the Ada-side interfaces.

Pipeline
--------

The bulk of the work happens the following phases:

1. ``_emit_enums()`` - iterates :data:``data.enums`` and emits standalone enumeration packages.
2. ``_emit_interfaces()`` - iterates :data:``data.interfaces`` and emits one package per interface.
3. ``_emit_widgets()`` - iterates :data:``data.binding`` and emits one package per
   widget/record/boxed type.
4. ``_emit_gdk_event_subclasses()`` - filters :data:``data.binding`` for Gdk event subclasses
   and emits one package per event subclass

Each phase delegates to :class:`GIRClass` instances created up-front
by :class:`GIR.__init__` while parsing the ``.gir`` files.

Communication protocol
----------------------

``binding.py`` reads two sources of truth and merges them in memory:

* The GIR XML trees, which describe what the C library exposes (types,
  methods, properties, signals).
* The :class:`binding_gtkada.GtkAdaPackage` overrides loaded from the
  ``toml_dir`` location, which describe what the Ada surface should look
  like (renames, type substitutions, hand-written bodies, extra ``with``
  clauses, ...).

The merged view is built up as :class:`adaformat.Package` objects (one
per Ada package) populated by :class:`GIRClass`. Once every class has
been generated, :meth:`GIR.generate` serialises every Package to disk.

Top-level classes
-----------------

* :class:`GIR` --- owner of the parsed GIR trees and of the
  ``self.packages`` dict that maps Ada package names to
  ``adaformat.Package`` output buffers. Also holds the global
  ``self.classes``/``self.interfaces``/``self.records``/...
  registries used to resolve cross-references between packages.

* :class:`GIRClass` --- one instance per Ada package being generated.
  Holds the GIR XML ``<class>`` (or ``<interface>``, ``<record>``,
  ``<union>``) node for the type being bound, the matching
  :class:`binding_gtkada.GtkAdaPackage` override, and emits the
  constructors / methods / properties / signals / interface impls /
  fields / virtual methods of the corresponding Ada package.

* :class:`SubprogramProfile` --- the parsed-and-overridden parameter
  list and return type for a single subprogram. Helpers turn the
  profile into :class:`adaformat.Subprogram` objects in any of the
  three "languages" (``ada``, ``ada->c``, ``c->ada``) used by the
  generator.

* :class:`GlobalsBinder` --- flat dictionary mapping a C identifier to
  the GIR XML node for the matching namespace-level ``<function>``
  (used when a ``.toml`` requests that a global function be bound
  inside a specific package).

See ``contrib/Documentation.md`` for a reference of the TOML override
schema that drives this generator.
"""

from __future__ import annotations

from xml.etree.cElementTree import parse, Element, QName, tostring
from adaformat import *
import copy
import textwrap
from binding_gtkada import GtkAda, GtkAdaMethod
from data import enums, interfaces, binding, manual_binding, user_data_params, destroy_data_params
import sys

# type hints
from typing import Any, Optional

# For parsing command line options
from optparse import OptionParser

# Python interpreter version check:
# this script does not work with Python version < 3.7 !

MIN_PY = (3, 7)
if sys.version_info < MIN_PY:
    installed = ".".join(map(str, sys.version_info[0:2]))
    required = ".".join(map(str, MIN_PY[0:2]))
    print(f"Need at least Python {required}, got version {installed}")
    quit(1)

# GIR XML namespace URIs. The .gir files use three XML namespaces: the
# core GObject-introspection namespace (default for most tags), plus
# extensions for glib- and C-specific attributes.
uri = "http://www.gtk.org/introspection/core/1.0"
glib_uri = "http://www.gtk.org/introspection/glib/1.0"
c_uri = "http://www.gtk.org/introspection/c/1.0"

# Pre-resolved ElementTree-style namespaced tag names for the GIR
# constructs we read. Resolving them once at import time means call
# sites can do `node.findall(nmethod)` etc. without paying the QName
# construction cost on every lookup.
cidentifier = QName(c_uri, "identifier").text
cidentifier_prefix = QName(c_uri, "identifier-prefixes").text
ctype_qname = QName(c_uri, "type").text
ggettype = QName(glib_uri, "get-type").text
gsignal = QName(glib_uri, "signal").text
glib_type_struct = QName(glib_uri, "type-struct").text
glib_type_name = QName(glib_uri, "type-name").text
glib_error_domain = QName(glib_uri, "error-domain").text
glib_fundamental = QName(glib_uri, "fundamental").text
glib_ref_func = QName(glib_uri, "ref-func").text
glib_unref_func = QName(glib_uri, "unref-func").text
namespace = QName(uri, "namespace").text
narray = QName(uri, "array").text
nbitfield = QName(uri, "bitfield").text
ncallback = QName(uri, "callback").text
nclass = QName(uri, "class").text
ndoc = QName(uri, "doc").text
ndocdeprecated = QName(uri, "doc-deprecated").text
nenumeration = QName(uri, "enumeration").text
nfield = QName(uri, "field").text
nfunction = QName(uri, "function").text
nimplements = QName(uri, "implements").text
ninterface = QName(uri, "interface").text
nmember = QName(uri, "member").text
nmethod = QName(uri, "method").text
nvirtualmethod = QName(uri, "virtual-method").text
nparam = QName(uri, "parameter").text
nparams = QName(uri, "parameters").text
nrecord = QName(uri, "record").text
nunion = QName(uri, "union").text
nreturn = QName(uri, "return-value").text
ntype = QName(uri, "type").text
nvalue = QName(uri, "value").text
nvarargs = QName(uri, "varargs").text
nconstant = QName(uri, "constant").text
ninstanceparam = QName(uri, "instance-parameter").text

# type annotations
type GIRNode = Element


class GIR(object):
    """Owner of all parsed ``.gir`` trees and of the in-memory Ada
    packages they map to.

    A single ``GIR`` instance is created by the script's entry point
    and shared with every :class:`GIRClass`. It plays two roles:

    * **Registry of GIR XML nodes**, indexed by the identifier each
      downstream lookup needs (``self.classes`` and
      ``self.ctype_interfaces`` by C type; ``self.interfaces`` by GIR
      ``name``; ``self.callbacks`` by Ada name; ``self.enums``,
      ``self.records`` and ``self.constants`` by C name;
      ``self.globals`` is a :class:`GlobalsBinder` holding namespace
      functions and type constructors by C identifier).
    * **Owner of the output Ada packages**, in
      ``self.packages`` (lower-cased Ada name to
      :class:`adaformat.Package`). ``self.ccode`` accumulates the C
      glue that will be written to the ``--c-output`` file.

    ``self.bound`` is the set of C names that have actually been bound;
    :meth:`show_unbound` uses it to print a summary at the end of the
    run.
    """

    def __init__(self, files):
        """Parse the given list of ``.gir`` files and populate the
        registries.
        """

        self.packages = dict()  # Ada name (lower case) -> Package instance
        self.ccode = ""
        self.classes = dict()  # Maps C name to a GIRClass instance
        self.class_names = dict()  # Maps qualified GIR names to GIRClass
        self.interfaces = dict()  # Maps qualified GIR names to interfaces
        self.ctype_interfaces = dict()  # Maps GIR's c:type to an interface
        self.callbacks = dict()  # Ada name to GIR XML node
        self.enums = dict()  # Maps C "name" to a GIR XML node
        self.globals = GlobalsBinder(self)  # global vars
        self.records = dict()  # Maps C "name" to a GIR XML node
        # Maps C "name" to a GIR XML node for constants
        self.constants = dict()

        self.bound = set()  # C names for the entities that have an Ada binding

        for filename in files:
            _tree = parse(filename)
            root = _tree.getroot()
            ns_name = root.find(namespace).get("name")

            identifier_prefix = root.find(namespace).get(cidentifier_prefix)

            k = "%s/%s" % (namespace, ncallback)
            for cl in root.findall(k):
                ct = cl.get(ctype_qname)
                type = Callback(naming.case(ct))
                naming.add_type_exception(cname=ct, type=type)
                ct = naming.type(ct).ada
                self.callbacks[ct] = cl

            k = "%s/%s" % (namespace, ninterface)
            for cl in root.findall(k):
                qname = "%s.%s" % (ns_name, cl.get("name"))
                intf = self._create_class(
                    root,
                    cl,
                    is_interface=True,
                    is_gobject=False,
                    identifier_prefix=identifier_prefix,
                )
                self.ctype_interfaces[cl.get(ctype_qname)] = intf
                self.interfaces[qname] = intf

            k = "%s/%s" % (namespace, nclass)
            for cl in root.findall(k):
                qname = "%s.%s" % (ns_name, cl.get("name"))

                # Some classes may not define c:type in GIR. Prefer explicit
                # per-project overrides from data.py to recover a ctype.
                ctype = cl.get(ctype_qname)
                if not ctype:
                    mapped = naming.girname_to_ctype.get(qname)
                    if mapped:
                        cl.set(ctype_qname, mapped.rstrip("*"))

                klass = self._create_class(
                    root,
                    cl,
                    is_interface=False,
                    identifier_prefix=identifier_prefix,
                )
                if getattr(klass, "ctype", None):
                    self.classes[klass.ctype] = klass
                    self.class_names[qname] = klass

            k = "%s/%s" % (namespace, nconstant)
            for cl in root.findall(k):
                self.constants[cl.get(ctype_qname)] = cl

            # Some <record> are defined with methods. They are bound the same
            # way in GtkAda, except that they do not derive from GObject

            k = "%s/%s" % (namespace, nrecord)
            for cl in root.findall(k):
                if cl.findall(nmethod):
                    qname = "%s.%s" % (ns_name, cl.get("name"))
                    klass = self._create_class(
                        root,
                        cl,
                        is_interface=False,
                        is_gobject=False,
                        identifier_prefix=identifier_prefix,
                    )
                    self.classes[cl.get(ctype_qname)] = klass
                    self.class_names[qname] = klass
                self.records[cl.get(ctype_qname)] = cl

            k = "%s/%s" % (namespace, nunion)
            for cl in root.findall(k):
                if cl.findall(nmethod):
                    qname = "%s.%s" % (ns_name, cl.get("name"))
                    klass = self._create_class(
                        root,
                        cl,
                        is_interface=False,
                        is_gobject=False,
                        identifier_prefix=identifier_prefix,
                    )
                    self.classes[cl.get(ctype_qname)] = klass
                    self.class_names[qname] = klass
                self.records[cl.get(ctype_qname)] = cl

            for enum_tag in (nenumeration, nbitfield):
                k = "%s/%s" % (namespace, enum_tag)
                for cl in root.findall(k):
                    self.enums[cl.get(ctype_qname)] = cl

            self.globals.add(root)

    def resolve_interface_name(self, name, namespace_name=None):
        """Resolve ``name`` to a known qualified interface name.

        ``name`` can be simple or qualified. For simple names, resolution is
        only attempted in ``namespace_name``.
        """

        if "." in name and name in self.interfaces:
            return name

        if namespace_name:
            scoped = "%s.%s" % (namespace_name, name)
            if scoped in self.interfaces:
                return scoped

        if "." in name:
            raise KeyError(
                "Unknown interface '%s', check `interfaces` in `data.py`" % name
            )

        raise KeyError("Unable to resolve interface '%s' to a qualified name" % name)

    def interface(self, name, namespace_name=None):
        """Return the interface object matching ``name``."""

        return self.interfaces[self.resolve_interface_name(name, namespace_name)]

    def resolve_class_name(self, name, namespace_name=None, raise_error=True):
        """Resolve ``name`` to the C type of a known class-like entity.

        ``name`` can be a C type, a qualified GIR name, or a simple GIR name
        scoped by ``namespace_name``.
        """

        if name in self.classes:
            return name

        if "." in name and name in self.class_names:
            return self.class_names[name].ctype

        if namespace_name:
            scoped = "%s.%s" % (namespace_name, name)
            if scoped in self.class_names:
                return self.class_names[scoped].ctype

        ctype = naming.girname_to_ctype.get(name)
        if ctype:
            normalized = ctype.rstrip("*")
            if ctype in self.classes:
                return ctype
            if normalized in self.classes:
                return normalized

        if not raise_error:
            return None

        if "." in name:
            raise KeyError(
                "Unknown class '%s', check `binding` in `data.py`" % name
            )

        raise KeyError("Unable to resolve class '%s' to a known type" % name)

    def klass(self, name, namespace_name=None, raise_error=True):
        """Return the class-like object matching ``name``."""
        n = self.resolve_class_name(name, namespace_name, raise_error);
        if n is None:
            return None
        else:
            return self.classes[n]

    def show_unbound(self):
        """Display the list of entities known in the GIR files, but that have
        no Ada binding.
        """

        print("Missing bindings:")
        count = 0
        for name in sorted(gir.interfaces.keys()):
            if name not in self.bound:
                sys.stdout.write("%-28s" % (name + "(intf)",))
                count += 1
                if (count % 4) == 0:
                    sys.stdout.write("\n")

        for name in sorted(gir.classes.keys()):
            if name not in self.bound:
                sys.stdout.write("%-28s" % name)
                # print '    "--%s", # Not tested yet, from Gio' % name
                count += 1
                if (count % 4) == 0:
                    sys.stdout.write("\n")

        print()

    def _get_class_node(self, rootNode, girname):
        """Find the <class> node in the same XML document as node that matches
        [girname].
        """
        k = "{%(uri)s}namespace/{%(uri)s}class" % {"uri": uri}
        for cl in rootNode.findall(k):
            if cl.get("name") == girname:
                return cl
        return None

    def _create_class(
        self,
        rootNode,
        node,
        is_interface,
        identifier_prefix,
        is_gobject=True,
        has_toplevel_type=True,
    ):
        return GIRClass(
            self,
            rootNode=rootNode,
            node=node,
            is_interface=is_interface,
            is_gobject=is_gobject,
            identifier_prefix=identifier_prefix,
            has_toplevel_type=has_toplevel_type,
        )

    def debug(self, element):
        """A debug form of element"""
        return tostring(element)

    def get_package(self, name, ctype, doc="", original_name=""):
        """Return a handle to an Ada package"""
        if not name.lower() in self.packages:
            pkg = self.packages[name.lower()] = Package(
                name=name,
                doc=gtkada.get_pkg(ctype).get_doc(),
                original_name=original_name,
            )
        else:
            pkg = self.packages[name.lower()]
            if original_name and not pkg.original_name:
                pkg.original_name = original_name

        if doc:
            pkg.doc = [doc] + pkg.doc

        return pkg

    def generate(self, out, cout):
        """Generate Ada code for all packages"""
        for pkg in self.packages.values():
            out.write(pkg.spec().encode("UTF-8"))
            out.write(b"\n")
            b = pkg.body().encode("UTF-8")
            if len(b) != 0:
                out.write(b)
                out.write(b"\n")

        cout.write(self.ccode.encode("UTF-8"))


class GlobalsBinder(object):
    """Flat dictionary of namespace-level functions and GIR constructors,
    keyed by C identifier.

    GIR exposes top-level (non-method) functions under
    ``<namespace>/<function>`` and constructors under their owning types.
    ``GlobalsBinder`` collects both across every parsed GIR file so that
    a TOML ``[[Pkg.function]]`` entry can resolve its ``id = "g_..."``
    to the matching XML node and bind it inside an arbitrary Ada package.
    """

    def __init__(self, gir):
        self.gir = gir
        self.globals = dict()

    def add(self, node):
        """Collect namespace functions and constructors of their types."""
        k = "{%(uri)s}namespace/{%(uri)s}function" % {"uri": uri}
        all = node.findall(k)
        all += node.findall(
            "{%(uri)s}namespace/*/{%(uri)s}constructor" % {"uri": uri}
        )
        if all is not None:
            for c in all:
                id = c.get(cidentifier)
                self.globals[id] = c

    def get_function(self, id):
        """Return the XML node for a namespace function or constructor."""
        return self.globals[id]


def _get_clean_doc(node):
    """
    Get the <doc> child node, and replace common unicode characters by their
    ASCII equivalent to keep the Ada specs more readable in a terminal.
    """

    doc = node.findtext(ndoc, "")
    if doc:
        doc = doc.replace("\u2019", "'").replace("\u201c", '"').replace("\u201d", '"')
    return doc


def _get_type(
    nodeOrType,
    allow_none=False,
    transfer_ownership="none",
    userecord=True,
    pkg=None,
):
    """Return the type of the GIR XML node.
    nodeOrType can be one of:
       * a string, given the name of the C type
       * an instance of CType, which is returned as is.
       * An XML node from which the information is gathered.

    `allow_none': see doc for CType.
    `pkg' is used to add with statements, if specified
    """
    if isinstance(nodeOrType, CType):
        return nodeOrType

    elif isinstance(nodeOrType, str):
        return naming.type(
            name=nodeOrType,
            cname=nodeOrType,
            userecord=userecord,
            transfer_ownership=transfer_ownership,
            allow_none=allow_none,
            pkg=pkg,
        )

    else:
        a = nodeOrType.find(narray)
        if a is not None:
            t = a.find(ntype)
            if t is not None:
                type = t.get(ctype_qname)
                name = t.get("name") or type  # Sometimes name is not set

                size = a.get("fixed-size", None)
                if size is not None:
                    type = "array_of_%s" % (type,)

                return naming.type(
                    name="array_of_%s" % name,
                    cname=type,
                    pkg=pkg,
                    isArray=True,
                    array_fixed_size=size,
                    transfer_ownership=transfer_ownership,
                    allow_none=allow_none,
                    userecord=userecord,
                )

        t = nodeOrType.find(ntype)
        if t is not None:
            if t.get("name") == "none":
                return None

            ctype_name = t.get(ctype_qname)
            const = False
            if ctype_name:
                if "const " in ctype_name:
                    ctype_name = ctype_name.replace("const ", "")
                    const = True
            return naming.type(
                name=t.get("name"),
                cname=ctype_name,
                userecord=userecord,
                transfer_ownership=transfer_ownership,
                allow_none=allow_none,
                pkg=pkg,
                const=const,
            )

        a = nodeOrType.find(nvarargs)
        if a is not None:
            # A function with multiple arguments cannot be bound
            # No need for an error message, we will already let the user know
            # that the function is not bound.
            return None

    print(f"Error: XML Node has unknown type: {nodeOrType} ({nodeOrType.attrib})")
    return None


class SubprogramProfile(object):
    """The parsed-and-overridden profile of a single subprogram.

    Built by :meth:`SubprogramProfile.parse` from a GIR XML node (a
    ``<method>``, ``<function>``, ``<callback>``, ``<virtual-method>``
    or ``<constructor>``) and the matching
    :class:`binding_gtkada.GtkAdaMethod` override. Once parsed, the
    profile can be turned into an :class:`adaformat.Subprogram` for any
    of the three "languages" understood by the generator (``ada``,
    ``ada->c`` or ``c->ada``) via :meth:`subprogram`.

    Attribute reference
    -------------------

    * ``node``: the GIR XML node the profile was parsed from.
    * ``gtkmethod``: the :class:`binding_gtkada.GtkAdaMethod` override
      applied on top of the GIR node.
    * ``params``: the list of :class:`adaformat.Parameter`. ``None``
      iff the subprogram has varargs (use :meth:`has_varargs`).
    * ``returns``: the return type, or ``None`` for a procedure.
    * ``returns_doc``: documentation for the return value, already
      prefixed with ``@return`` when non-empty.
    * ``doc``: list of documentation paragraphs for the subprogram.

    Sentinels for callback bindings
    -------------------------------

    A method with a callback parameter has up to three indices into
    ``params`` that say how to connect that callback:

    * ``callback_param``: list of indices of the callback parameters.
      Empty list means "no callback".
    * ``callback_scope``: GIR lifetime of the callback (``call``, ``async``
      or ``notified``). Only single-callback bindings are supported.
    * ``user_data_param``: index of the closure/user-data parameter,
      or ``-1`` when the callback has no user-data.
    * ``destroy_param``: index of the destroy-notify parameter, or
      ``-1`` when there is no destroy callback.
    """

    def __init__(self, node: GIRNode, gtkmethod: Optional[GtkAdaMethod] = None):
        self.node = node  # the XML node for this profile
        self.gtkmethod = gtkmethod
        self.params: Optional[list[Parameter]] = None  # None if we have varargs
        self.throws: bool = node.get('throws', '0') == '1'
        # True if a function can report an error

        self.returns: Optional[CType] = None  # return value (None for a procedure)
        self.returns_doc: str = ""  # documentation for returned value
        self.doc: str | list[str] = ""  # documentation for the subprogram

        # The following fields are used to handle callback parameters
        # and generate an Ada generic

        self.callback_param: list[int] = []  # indexes of the callback parameter
        self.callback_scope: str = ""
        self.user_data_param: int = -1  # index of the "user data" parameter
        self.destroy_param: int = -1  # index of the parameter to destroy data

    def __repr__(self):
        return "<SubprogramProfile %s>" % self.node.get("name")

    @staticmethod
    def parse(
        node: GIRNode,
        gtkmethod: GtkAdaMethod,
        pkg: Optional[Package] = None,
        ignore_return: bool = False,
    ) -> SubprogramProfile:
        """Parse the parameter info and return type info from the XML
        GIR node, overriding with info from the toml package.
        gtkmethod is the GtkAdaMethod that contains the overriding for the
        various method attributes.
        If pkg is specified, with statements are added as necessary.

        If ignore_return is True, the return type is not parsed. This is
        used for constructors, so that we do not end up adding extra 'with'
        statements in the generated package.
        """
        profile = SubprogramProfile(node, gtkmethod)

        # make sure to init the 'returns' field before the parameters, to be
        # able to correctly set the parameters direction ('in out' or 'out'
        # case)
        if not ignore_return:
            profile.returns = profile._returns(node, gtkmethod, pkg=pkg)

        profile.params = profile._parameters(node, gtkmethod, pkg=pkg)

        # Error should be the last parameter in the list
        if profile.throws:
            ERROR_PARAM = Parameter(
            name = "Error",
            type = "Glib.Error.GError",
            doc = "@param Error the return location for a recoverable error",
            mode = "out",
            c_mode="out",
            ownership="full",
            is_caller_allocates=True)

            # Make sure this is the last parameter
            profile.params.append (ERROR_PARAM)
            if pkg is not None:
                pkg.add_with("Glib.Error", specs=True)
                pkg.add_use_type ("Glib.Error.GError")
            if profile.returns:
                profile.returns.allow_none = True

        profile.doc = profile._getdoc(gtkmethod, node)
        if gtkmethod.return_as_param() is not None:
            if profile.returns_doc:
                doc = profile.returns_doc.split(" ", 1)[-1]
                profile.doc.append(
                    "@lastparam %s " % gtkmethod.return_as_param() + doc
                )
        else:
            if profile.returns_doc:
                profile.doc.append(profile.returns_doc)
        return profile

    @staticmethod
    def setter(node: GIRNode, pkg: Optional[Package] = None) -> SubprogramProfile:
        """Create a new SubprogramProfile for a getter"""
        profile = SubprogramProfile(node)
        profile.params = [Parameter("Value", _get_type(node, pkg))]
        return profile

    def callback_param_info(self):
        """If there is one or more callback parameters in this profile, return
        them so that we can generate the appropriate function.  Returns None
        if there are no such parameters.
        """
        if not self.callback_param:
            return None
        return [self.params[p] for p in self.callback_param]

    def callback_destroy(self):
        if self.destroy_param < 0:
            return None
        return self.params[self.destroy_param]

    def callback_user_data(self):
        """Returns the name of the "user_data" parameter"""

        if self.user_data_param == -1:
            return None
        return self.params[self.user_data_param].name

    def has_varargs(self):
        return self.params is None

    def direct_c_map(self):
        """Whether all parameters and return value can be mapped directly from
        C to Ada.
        """
        for p in self.params:
            # If a parameter is not mapped in Ada, we need an actual body
            if not p.direct_c_map() or not p.ada_binding:
                return False
        return self.returns is None or self.returns.direct_c_map()

    def c_params(
        self, localvars: list[Local_Var], code: list[str]
    ) -> list[Parameter]:
        """Returns the list of parameters for an Ada function that would be
        a direct pragma Import. local variables or additional code will
        be extended as needed to handle conversions (appended in place to
        `localvars`/`code`).
        """
        assert isinstance(localvars, list)
        assert isinstance(code, list)

        result = []
        for p in self.params:
            n = p.name
            is_temporary = False

            # Restore original mode only for arrays now
            # because generator is not adopted for c_mode = p.c_mod and
            # generates incorrect code for example for instance parameters
            c_mode = p.mode
            if p.type.isArray and p.c_mode == "out" and p.is_caller_allocates:
                # C expects an allocated array like for "in out" mode
                # so we will pass an address of buffer's first element
                # and do not expect allocation in C
                c_mode = "in"

            # Pass the array as is, without creating temporary variable
            as_array = (
                p.type.isArray
                and p.is_caller_allocates
                and p.c_mode in ("in", "in out", "out")
            )

            # An "access" parameter is already a pointer to the caller's
            # variable, and C documents null as "I do not want this output".
            # It is therefore passed to C as it is, exactly like for a
            # procedure: no local copy, and a null reaches C unchanged so
            # that C does not compute a value nobody will read. The copy
            # back, if the type needs a conversion, is emitted (guarded)
            # by CType.as_call.

            if (
                self.returns is not None
                and p.mode not in ("in", "access", "not null access")
                and p.ada_binding
                and as_array is False
            ):
                n = "Acc_%s" % p.name
                var = Local_Var(
                    name=n,
                    aliased=True,
                    default="" if p.mode != "in out" else p.name,
                    type=p.type,
                )
                var.type.userecord = False
                localvars.append(var)

                is_temporary = p.mode != "out"
                code.append("%s := %s;" % (p.name, var.name))

            # If we do not bind the parameter in the Ada profile, we will need
            # to substitute its default value instead. But we don't want to
            # systematically put the default value, which is in Ada. We would
            # end up with Interfaces.C.Strings.chars_ptr=""

            result.append(
                Parameter(
                    name=n,
                    mode=c_mode,
                    type=p.type,
                    for_function=self.returns is not None,
                    default=p.default if not p.ada_binding else None,
                    is_temporary_variable=is_temporary,
                    ada_binding=p.ada_binding,
                    c_mode=p.c_mode,
                    ownership=p.ownership,
                    is_caller_allocates=p.is_caller_allocates,
                )
            )

        return result

    def set_class_wide(self):
        """This profile is not for a primitive operation, but for a class-wide
        operation.
        """
        if isinstance(self.params[0].type, GObject):
            self.params[0].type.classwide = True

    def add_param(self, pos, param):
        """Add a new parameter in the list, at the given position"""
        self.params.insert(pos, param)
        if self.callback_param:
            self.callback_param = [
                p + 1 if p >= pos else p for p in self.callback_param
            ]
        if self.user_data_param >= 0 and self.user_data_param >= pos:
            self.user_data_param += 1
        if self.destroy_param >= 0 and self.destroy_param >= pos:
            self.destroy_param += 1

    def add_self_param(self, pkg: Package, own_cname: str, inherited: bool):
        """Add a Self parameter to the list of parameters.
        The exact type of the parameter depends on several criteria.

        :param own_cname: the C type name of the class this profile is
          being generated into (GIRClass._subst["cname"]). Needed as an
          explicit argument separately from `self.gtkmethod`, since for a
          method inherited from an interface `self.gtkmethod` describes
          the interface's own declaration, not the concrete class we are
          attaching Self to.
        :param bool inherited: should be true if this is for a subprogram
          inherited from an interface (in which case we force the type of
          Self to be that of the child, not the interface type as described
          in the gir file)
        """

        gtkmethod = self.gtkmethod

        # Try to extract the type of the parameter from the instance-parameter
        # node.
        t = None
        ip = None
        ownership="none"
        if not inherited:
            try:
                ip = next(self.node.iter(ninstanceparam))
                name = ip.get("name", None)
                ownership = ip.get("transfer-ownership", "none")
                gtktype = gtkmethod.get_param(name).get_type(None)

                if gtktype is not None:
                    # take in account type set in *.toml file
                    if isinstance (gtktype, CType):
                        gtktype = gtktype.as_ada_param(pkg)
                    t = naming.type(
                        name=name,
                        cname=gtktype,
                        useclass=gtkmethod.is_class_wide(),
                    )
                else:
                    ipt = ip.find(ntype)
                    if ipt is not None:
                        ctype_name = ipt.get(ctype_qname)
                        if ctype_name:
                            ctype_name = ctype_name.replace("const ", "")
                        t = naming.type(
                            name=ipt.get("name"),
                            cname=ctype_name,
                            useclass=gtkmethod.is_class_wide(),
                        )
            except StopIteration:
                t = None

        # There was no instance-parameter node, guess the type from the
        # package name

        if t is None:
            t = naming.type(
                own_cname,
                cname=own_cname,
                useclass=gtkmethod.is_class_wide(),
            )

        gtkparam = gtkmethod.get_param("self")
        pname = gtkparam.ada_name() or "Self"

        # A few C functions accept a null instance and document what they
        # return in that case (pango_font_get_font_map, for instance). Such
        # a Self must be bound as a plain "access", and converted with
        # Get_Object_Or_Null rather than Get_Object. It also has to be made
        # class-wide: a controlling operand of a dispatching call may not be
        # null, so a primitive operation could never be handed the very null
        # value it accepts.
        if ip is not None and isinstance(t, GObject):
            if gtkparam.allow_none(girnode=ip):
                t.allow_none = True
                t.classwide = True

        direction = gtkparam.get_direction() or "in"
        if direction in ("out", "access", "not null access"):
            mode = direction
        elif direction == "inout":
            mode = "in out"
        else:
            if isinstance (t, Record) and t.is_ptr:
                if ip is not None and (
                    ip.get("optional", "0") == "1"
                    or ip.get("allow-none", "0") == "1"
                ):
                    if t.is_constant:
                        mode = "access constant"
                    else:
                        mode = "access"
                else:
                    mode = "not null access"
            else:
                mode = "in"

        self.add_param(0, Parameter(name=pname, type=t, mode=mode, ownership=ownership))

    def replace_param(self, name_or_index, type):
        """Overrides the type of a parameter"""
        if name_or_index is None:
            return

        if isinstance(name_or_index, int):
            self.params[name_or_index].set_type(type)
        else:
            for idx, p in enumerate(self.params):
                if p.name.lower() == name_or_index.lower():
                    self.params[idx].set_type(type)
                    return

    def remove_param(self, names):
        """Remove parameters with the given names from the list"""
        assert isinstance(names, list)

        for n in names:
            if n is not None:
                n = n.lower()
                for p in self.params:
                    if p.name.lower() == n:
                        self.params.remove(p)
                        break

    def find_param(self, names):
        """Return the first name for which there is a parameter"""
        for n in names:
            lo = n.lower()
            for p in self.params:
                if p.name.lower() == lo:
                    return n
        return None

    def unset_default_values(self):
        """Remove the default values for the parameters"""
        for p in self.params:
            p.default = None

    def _wrap_stmt(
        self,
        stmt: str,
        success: bool=True
    ) -> list[str]:

        wrapped_return = []
        if self.throws:
            op = '=' if success else '/='
            wrapped_return = [
                f"if Error {op} null then ",
                stmt,
                "end if;"
            ]
        else:
            wrapped_return = [stmt]
        return wrapped_return


    def _wrap_var_return(
        self,
        call_obj: CodeCall,
        return_type: CType,
        returnvar: str
    ) -> list[str]:
        wrapped_return = []
        if (
            not self.throws
            or return_type.ada == "Boolean"
        ):
            wrapped_return.append(f"return {returnvar};")
            return wrapped_return

        if isinstance(return_type, (UTF8, UTF8_List)):
            null_val = return_type.null_value

            # If we need to a free a temporary variable,
            # returnvar will already have the free call embedded
            # but we need to add it explicitly for null_val

            if return_type.transfer_ownership != "none" and call_obj.tmpvars:
                cleanup_func = 'g_strfreev (%s);'
                if isinstance(return_type, UTF8):
                    cleanup_func = return_type.cleanup
                elif return_type.transfer_ownership == "container":
                    cleanup_func = 'Gtkada.Bindings.g_free (%s);'

                # Work one step backwards:
                # Subprogram.call will append a temporary variable
                # when return_type requires freeing
                # => get last variable
                tmp_return = call_obj.tmpvars[-1].name
                cleanup = cleanup_func % tmp_return
                wrapped_return += [
                        "if Error = null then",
                        f"return {returnvar};",
                        "else",
                        cleanup,
                        f"return {null_val};",
                        "end if;"
                    ]
            else:
                wrapped_return += [
                    'return',
                    '(if Error = null then',
                    returnvar,
                    'else',
                    null_val,
                    ');'
                ]
        elif return_type.null_name():
            # This relies on the interface generate method emitting this:
            # Null_{typename} : constant {typename} := {typename} (Null_Interface);
            wrapped_return += [
                'return',
                '(if Error = null then',
                returnvar,
                'else',
                return_type.null_name(),
                ');'
            ]
        elif isinstance (return_type, (GObject, Proxy, Enum)):
            wrapped_return.append(f"return {returnvar};")

        else:
            # Emit incorrect code FOR NOW
            return_stmt = f"return {returnvar}; -- FIXME ({return_type.ada} : {return_type.__class__})"
            wrapped_return.append (return_stmt)
        return wrapped_return

    def _build_return_stmt(
        self,
        cname: str,
        subp_call: CodeCall,
    ) -> list[str]:
        """
        Check for function or procedure return values.
        Add any memory free calls required,
        and wrap in error checks if necessary.
        """

        # Wire up call components
        ret_stmt = subp_call.precall
        if subp_call.call:
            ret_stmt.append (subp_call.call + ';')
        ret_stmt += subp_call.postcall
        ret_stmt += subp_call.freecall

        retvar = subp_call.returnvar
        ret_as_param = self.gtkmethod.return_as_param() if self.gtkmethod else None

        # procedure: write return value to a location
        if ret_as_param is not None:
            assert (
                subp_call.returnvar is not None
            ), "Must have a return value in %s => %s" % (cname, subp_call)
            assign_stmt = f"{ret_as_param} := {subp_call.returnvar};"
            ret_stmt += self._wrap_stmt(assign_stmt)

        # function: wrap a return statement
        elif retvar and self.returns:

            if (self.throws
                and isinstance(self.returns, (GObject, Proxy))
                and not self.returns.null_name()):
                var_return = "Return_Obj"
                assign_stmt = f"{var_return} := {retvar};"

                var = Local_Var(
                        name=var_return,
                        type=self.returns.ada,
                        default=self.gtkmethod.default_return() if self.gtkmethod else "",
                      )
                var.force_default()

                subp_call.tmpvars.insert(0, var)
                ret_stmt += self._wrap_stmt (assign_stmt)
                ret_stmt.append (f'return {var_return};')
            else:
                ret_stmt += self._wrap_var_return(
                    subp_call,
                    self.returns,
                    retvar)
        return ret_stmt

    def subprogram(
        self,
        name: str,
        showdoc: bool = True,
        local_vars: list[Local_Var] = [],
        code: list[str] = [],
        convention: Optional[str] = None,
        lang: str = "ada",
        indent : int = 3,
        catch_exception: bool = False,
    ) -> Subprogram:
        """Return an instance of Subprogram with the corresponding profile.
        lang is one of "ada", "c->ada" or "ada->c".
        """

        params = self.params
        if lang == "ada":
            params = [p for p in self.params if p.ada_binding]

        subp = Subprogram(
            name=name,
            plist=params,
            returns=self.returns,
            showdoc=showdoc,
            doc=self.doc,
            lang=lang,
            local_vars=local_vars,
            code=code,
            indent=indent,
            catch_exception=catch_exception,
        )
        subp.convention = convention or self.gtkmethod.convention()

        if name != "":
            depr = self.node.get("deprecated")
            if depr is not None:
                subp.mark_deprecated(
                    "\nDeprecated since %s, %s"
                    % (self.node.get("deprecated-version"), depr)
                )
            elif self.gtkmethod and self.gtkmethod.is_obsolete():
                subp.mark_deprecated("Deprecated")

        return subp

    def _getdoc(self, gtkmethod, node):
        doc = gtkmethod.get_doc(default=_get_clean_doc(node))
        if node.get("version"):
            doc.append("Since: gtk+ %s" % node.get("version"))
        return doc

    def _parameters(
        self, c: GIRNode, gtkmethod: GtkAdaMethod, pkg: Optional[Package]
    ) -> list[Parameter]:
        """Parse the <parameters> child node of c"""
        if c is None:
            return []

        params = c.find(nparams)
        if params is None:
            return []

        # Check whether we'll bind to a procedure or to a function
        is_function = self.returns and not gtkmethod.return_as_param()

        result = []

        for p_index, p in enumerate(params.findall(nparam)):
            name = p.get("name")
            if name == "...":
                name = "varargs"

            gtkparam = gtkmethod.get_param(name=name)
            adan = gtkparam.ada_name()

            ada_binding = adan is None or adan != ""
            name = adan or name  # override default computed name

            default = gtkparam.get_default()

            # An output that the C side documents as optional (GIR
            # optional="1", i.e. C accepts NULL) stays "access ... := null",
            # so that an Ada caller can decline it too; Ada mode "out" would
            # hide that optionality. A "direction" pinned in the TOML always
            # wins. Restricted to functions: the procedures generated before
            # this rule have shipped with an "out" profile for years.
            pinned_direction = gtkparam.get_direction()
            direction = pinned_direction or p.get("direction", "in")
            if (
                is_function
                and pinned_direction is None
                and direction in ("out", "inout")
                and p.get("optional") == "1"
            ):
                direction = "access"
                default = default or "null"

            assert direction in ("in", "out", "inout", "access", "not null access"), (
                "Invalid value for direction: '%s'" % direction
            )

            allow_none = gtkparam.allow_none(girnode=p) or default == "null"
            nodeOrType = gtkparam.get_type(pkg=pkg) or p

            type = _get_type(
                nodeOrType=nodeOrType,
                allow_none=allow_none,
                userecord=default != "null",
                pkg=pkg,
            )

            if isinstance(type, Callback):
                # Many GIR callbacks omit allow-none even when NULL is valid
                # (for example, clearing a default sort function). Preserve
                # their nullable profiles unless null is explicitly excluded.
                type.allow_none = (
                    gtkparam.allow_none(girnode=p, default="1") or default == "null"
                )

            if type is None:
                if nodeOrType.find(nvarargs) is not None:
                    type = gtkmethod.get_param("varargs").get_type(pkg=pkg)
                else:
                    type = gtkmethod.get_param(name).get_type(pkg=pkg)
                if type is None:
                    return None
                type = _get_type(type)

            if not default and allow_none and isinstance(type, UTF8):
                default = '""'

            if (
                p.get("scope", "") in ("notified", "call", "async")
                or p.get("closure", "") != ""
            ):

                # "async" callbacks keep their closure until completion.
                # Ignore destroy callbacks, which are handled separately.

                if (
                    p.get("scope") != "async"
                    or type.ada != "Glib.G_Destroy_Notify_Address"
                ):
                    self.callback_param.append(p_index)
                    self.callback_scope = p.get("scope", "")
                    self.user_data_param = int(p.get("closure", "-1"))
                    self.destroy_param = int(p.get("destroy", "-1"))

            is_allocated = (
                gtkparam.get_caller_allocates() or p.get("caller-allocates", None)
            ) == "1"

            ownership = (
                gtkparam.get_transfer_ownership() or p.get("transfer-ownership", "none")
            ) == "full"

            if isinstance(type, UTF8) and direction != "in" and not is_allocated:
                # C chooses the length of a char** result. A fixed-length
                # UTF8_String cannot receive it, even through an access value.
                # Keep optional outputs nullable, and free owned C strings
                # after copying them into the unbounded Ada value.
                type = UTF8_Output()
                type.allow_none = allow_none
                type.transfer_ownership = "full" if ownership else "none"
                if default == '""':
                    default = type.null_value
                if pkg:
                    type.add_with(pkg)

            if direction == "inout":
                c_mode = "in out"
            elif direction in ("out"):
                if (
                    isinstance (type, Record)
                    and type.is_ptr
                    and p.get("caller-allocates", "0") == "1"
                ):
                    c_mode = "not null access"
                else:
                    c_mode = direction
            elif direction in ("access", "not null access"):
                c_mode = direction
            elif pinned_direction == "in":
                # An explicit "in" in the TOML overrides the pointer
                # heuristic below, for a C input that happens to be a pointer.
                c_mode = "in"
            elif type.is_ptr:
                if isinstance (type, Record):
                    if p.get("optional", "0") == "1" or p.get("allow-none", "0") == "1":
                        c_mode = "access"
                    else:
                        c_mode = "not null access"
                else:
                    c_mode = "in out"
            else:
                c_mode = "in"

            # Ada 2012 allows "out"/"in out" parameters for functions, so the
            # Ada mode is always the mode C asks for. A parameter that the C
            # side genuinely allows to be NULL is turned into "access" above,
            # either from the GIR or from a direction pinned in the TOML.
            mode = c_mode

            doc = _get_clean_doc(p)
            if doc and ada_binding:
                doc = "@param %s %s" % (naming.case(name), doc)
            else:
                doc = ""

            result.append(
                Parameter(
                    name=naming.case(name),
                    type=type,
                    mode=mode,
                    default=default,
                    ada_binding=ada_binding,
                    doc=doc,
                    c_mode=c_mode,
                    ownership=ownership,
                    is_caller_allocates=is_allocated,
                )
            )

        return result

    def _returns(
        self, node: GIRNode, gtkmethod: GtkAdaMethod, pkg: Optional[Package]
    ) -> Optional[CType]:
        """Parse the method's return type"""

        returns = gtkmethod.returned_c_type()
        ret = node.find(nreturn)
        if ret is None:
            # For a <field>, the method's return value will be the type
            # of the field itself
            ret = node
        else:
            if not any("@return" in s for s in gtkmethod.get_doc("")):
                self.returns_doc = _get_clean_doc(ret)
                if self.returns_doc:
                    self.returns_doc = "@return %s" % self.returns_doc

        ownership = gtkmethod.transfer_ownership(ret)
        result = None

        if returns is None:
            result = _get_type(
                ret,
                pkg=pkg,
                transfer_ownership=ownership,
            )
        else:
            result = naming.type(
                name=None,
                cname=returns,
                pkg=pkg,
                transfer_ownership=ownership)

        if result is not None and result.print_ownership_comment():
            if self.returns_doc != "":
                if not self.returns_doc.endswith("."):
                    self.returns_doc += "."
                self.returns_doc += " Has transfer-ownership='%s'." % ownership

        return result


class GIRClass(object):
    """One instance per Ada package being generated from a GIR ``<class>``,
    ``<interface>``, ``<record>`` or ``<union>``.

    A :class:`GIRClass` owns the GIR XML node for the bound type, the
    matching :class:`binding_gtkada.GtkAdaPackage` (``self.gtkpkg``) and
    the :class:`adaformat.Package` it emits into (``self.pkg``, created
    by :meth:`generate`). All the ``_handle_*``, ``_emit_*``,
    ``_constructors``, ``_methods``, ``_functions``, ``_signals``,
    ``_properties``, ``_fields``, ``_virtual_methods``,
    ``_implements`` and ``_globals`` helpers contribute pieces of the
    final Ada spec and body to ``self.pkg``.

    Shape flags (mutually exclusive)
    --------------------------------

    The "shape" of the generated Ada type is decided once in
    ``__init__`` and stored as boolean flags. At most one of them is
    set on a given instance:

    * ``is_interface``: this is a GIR ``<interface>``; emit a
      ``GType_Interface`` Ada type.
    * ``is_gobject``: a regular ``GObject``-derived class; emit a
      tagged ``_Record`` type with an access discriminant.
    * ``is_boxed``: an opaque ``<record>`` with a ``GBoxed`` type
      tag --- emit an Ada tagged type built on :class:`adaformat.Tagged`.
    * ``is_proxy``: a record forced to a :class:`adaformat.Proxy` by an
      explicit type_exception (so we treat it as an opaque C pointer).
    * ``is_record``: a ``<record>`` with public fields, emitted as a
      plain Ada record.
    * ``has_toplevel_type``: False when this instance only contributes
      methods/functions to another package (e.g. for the global
      ``enums`` packages); no type declaration is emitted.

    Substitution helper
    -------------------

    ``self._subst`` is the dict passed to every ``"...%(name)s..." %
    self._subst`` template in the code-generation snippets. It carries
    the Ada type name (``typename``), the package name (``name``),
    the original C type (``cname``) and --- once :meth:`generate` has
    been called --- the resolved parent type (``parent`` and
    ``parent_pkg``).
    """

    def __init__(
        self,
        gir: GIR,
        rootNode: GIRNode,
        node: GIRNode,
        identifier_prefix: str,
        is_interface: bool = False,
        is_gobject: bool = True,
        has_toplevel_type: bool = True,
    ):
        """If has_toplevel_type is False, no widget type is generated"""

        self.gir = gir
        self.node = node
        self.rootNode = rootNode
        self.ctype = self.node.get(ctype_qname)

        # fundamental classes
        self.is_parent_fundamental = False
        self.is_fundamental = False
        self.has_ref = False
        self.has_unref = False
        # process only Gtk* Gsk* fundamental classes only
        if self.ctype is not None and (
            self.ctype.startswith("Gtk") or self.ctype.startswith("Gsk")):
            self.is_parent_fundamental = self.node.get(glib_fundamental) == "1"
            if self.is_parent_fundamental:
                if self.node.get("parent", None) is None:
                    self.is_fundamental = True
                else:
                    if '.' in self.node.get("parent", None):
                        # do not process fundamental classes based on external GIR file
                        self.is_parent_fundamental = False
                        self.is_fundamental = False

        if not self.ctype:
            print(f"no c:type defined for {self.node.get(glib_type_name)}")
            return

        self._private = ""
        self._generated = False
        self.identifier_prefix = identifier_prefix
        self.implements = dict()  # Implemented interfaces
        self.is_gobject = is_gobject
        self.is_interface = is_interface
        self.has_toplevel_type = has_toplevel_type
        self.callbacks = set()  # The callback functions
        self.pkg = None  # Instance of Package(), that we are generating

        # List of Convert(...) functions that were implemented
        self.conversions = dict()

        self.__marshallers = set()  # The generated marshallers

        # Search for the GtkAda binding information

        self.gtkpkg = gtkada.get_pkg(self.ctype)
        doc_deprecated_elem = self.node.find(ndocdeprecated)
        if doc_deprecated_elem is not None:
            doc_text = doc_deprecated_elem.text or ""
            self.gtkpkg.mark_obsolete_from_gir("doc-deprecated", doc_deprecated_text=doc_text)

        if not self.gtkpkg.bindtype:
            self.has_toplevel_type = False
            self.is_gobject = False

        # Is this a binding for an opaque C record (not a GObject). In this
        # case, we bind it as an Ada tagged type so that we can use the
        # convenient dot notation for primitive operations. This is only doable
        # if there is no public field that should be user visible in the
        # record. Otherwise, we'll map to a standard Ada record
        # (self.is_record)

        self.is_proxy = False
        self.is_boxed = False
        self.is_boxed = self.node.tag == nrecord and (
            not self.node.findall(nfield) or self.node.get("introspectable", "1") == "0"
        )
        self.is_record = self.node.tag == nrecord and not self.is_boxed

        ns_node = self.rootNode.find(namespace)
        self.namespace_name = ns_node.get("name") if ns_node is not None else None
        self.is_gdk_event_subclass = (
            self.node.tag == nclass
            and ns_node is not None
            and ns_node.get("name") == "Gdk"
            and self.node.get("parent") == "Event"
            and self.ctype != "GdkEvent"
        )

        if (
            self.is_boxed
            and naming.type_exceptions.get(self.ctype) is not None
            and isinstance(naming.type_exceptions.get(self.ctype), Proxy)
        ):
            self.is_proxy = True
            self.is_boxed = False

        # Register naming exceptions for this class

        n = naming.case(self.ctype)

        into = self.gtkpkg.into()
        ada = self.gtkpkg.ada_name()
        if ada:
            pkg = ada
        elif into:
            into = naming.case(into)
            pkg = naming.protect_keywords(into.replace("_", ".", 1))
        elif self.is_gdk_event_subclass and n.startswith("Gdk_"):
            pkg = "Gdk.Event.%s" % n[len("Gdk_") :]
        else:
            pkg = naming.protect_keywords(n.replace("_", ".", 1))

        pkg = "%s.%s" % (pkg, n)
        naming.add_girname(girname=n, ctype=self.ctype)
        if self.is_interface and self.namespace_name:
            # Properties may use the qualified GIR name without a c:type.
            naming.add_girname(
                girname="%s.%s" % (self.namespace_name, self.node.get("name")),
                ctype=self.ctype,
            )

        if has_toplevel_type:
            ctype = self.ctype
            if is_interface:
                t = Interface(pkg)
            elif self.is_parent_fundamental:
                t = Fundamental(pkg)
            elif is_gobject:
                t = GObject(pkg)
            elif self.is_proxy:
                t = Proxy(pkg)
            elif self.is_boxed:
                t = Tagged(pkg)
            else:
                t = Record(pkg)

            naming.add_type_exception(cname=ctype, type=t)
            classtype = naming.type(name=self.ctype)
            typename = classtype.ada
            self.name = package_name(typename)
            if ada is not None:
                self.name = ada

            self.ada_package_name = self.name

            if not self.has_toplevel_type:
                # Compute the package name ignoring the type_exceptions. For
                # instance, we have defined that GdkWindow is mapped to
                # Gdk.Gdk_Window, but the operations should go into the package
                # Gdk.Window.Gdk_Window.
                self.ada_package_name = package_name(pkg)

            # When ada_access_root is set the canonical Ada name for the type
            # is the one declared in the namespace root package (e.g.
            # Gdk.Gdk_Display instead of Gdk.Display.Gdk_Display).
            # Re-register the type exception so that every cross-package
            # reference resolves to that name, while self.name (the Ada child
            # package) is left unchanged.
            if self.gtkpkg.ada_access_root() and "." in pkg:
                namespace_pkg = pkg.split(".", 1)[0]
                root_ada_name = "%s.%s" % (namespace_pkg, n)
                if is_interface:
                    t_root = Interface(root_ada_name)
                elif is_gobject:
                    t_root = GObject(root_ada_name)
                    # Keep the child-package record name so that _Record
                    # references strip correctly within the defining package.
                    t_root.record_ada = pkg[: pkg.rfind(".")] + "." + n + "_Record"
                elif self.is_proxy:
                    t_root = Proxy(root_ada_name)
                elif self.is_boxed:
                    t_root = Tagged(root_ada_name)
                elif self.is_parent_fundamental:
                    t_root = Fundamental(root_ada_name)
                else:
                    t_root = Record(root_ada_name)
                naming.add_type_exception(cname=ctype, type=t_root, override=True)

        else:
            typename = ""
            self.name = package_name(pkg)
            self.ada_package_name = self.name

        self.gtkpkg.register_types(adapkg=self.ada_package_name)

        # Compute information that will be used for the binding

        self._subst = {  # for substitution in string templates
            "name": self.name,
            "typename": base_name(typename),
            "cname": self.ctype or "",
            "classname" : self.node.get("name") or ""
        }

    def _handle_function(
        self,
        section: Section,
        c: GIRNode,
        ismethod: bool = False,
        gtkmethod: Optional[GtkAdaMethod] = None,
        showdoc: bool = True,
        isinherited: bool = False,
    ):
        """Top-level entry point for binding a GIR ``<function>`` or
        ``<method>`` node ``c``. Reads the TOML override (or honours
        ``gtkmethod`` when one was already resolved by the caller),
        parses the profile and delegates to
        :meth:`_handle_function_internal` to add the corresponding
        Ada subprogram to ``section``. If the TOML says
        ``bind = false`` we only register the C name so warnings
        are not raised later.
        """
        cname = c.get(cidentifier)

        if (
            self.is_fundamental
            and (
                 self.node.get(glib_ref_func) == cname
                 or self.node.get(glib_unref_func) == cname
            )
        ):
            # do not make ref/unref visible for fundamental types
            return

        if gtkmethod is None:
            gtkmethod = self.gtkpkg.get_method(cname=cname)

        if gtkmethod.bind():
            profile = SubprogramProfile.parse(node=c, gtkmethod=gtkmethod, pkg=self.pkg)
            self._handle_function_internal(
                section,
                node=c,
                cname=cname,
                gtkmethod=gtkmethod,
                profile=profile,
                showdoc=showdoc,
                ismethod=ismethod,
                isinherited=isinherited,
            )
        else:
            naming.add_cmethod(
                cname, gtkmethod.ada_name() or cname
            )  # Avoid warning later on

    def _func_is_direct_import(self, profile: SubprogramProfile) -> bool:
        """Whether a function with this profile
        should be implemented directly as a pragma Import, rather than
        require its own body.
        """
        return not self.is_gobject and not self.is_boxed and profile.direct_c_map()

    def _handle_function_internal(
        self,
        section: Section,
        node: GIRNode,
        cname: str,
        gtkmethod: GtkAdaMethod,
        profile: SubprogramProfile,
        showdoc: bool = True,
        adaname: Optional[str] = None,
        ismethod: bool = False,
        isinherited: bool = False,
    ) -> Optional[Subprogram]:
        """Generate a binding for a function.,
        This returns None if no binding was made, an instance of Subprogram
        otherwise.
        `adaname' is the name of the generated Ada subprograms. By default,
        it is computed automatically from either binding.toml or the "name"
        attribute of `node'.
        `profile' is an instance of SubprogramProfile
        """
        assert isinstance(profile, SubprogramProfile)

        if profile.has_varargs() and gtkmethod.get_param("varargs").node is None:
            naming.add_cmethod(cname, cname)  # Avoid warning later on.
            print(f"No binding for {cname}: varargs")
            return None
        body = gtkmethod.get_body()

        is_import = (
            self._func_is_direct_import(profile)
            and not body
            and not gtkmethod.return_as_param()
        )

        adaname = adaname or gtkmethod.ada_name() or node.get("name").title()
        # Remove trailing underscores
        if adaname.endswith('_'):
            adaname = adaname.rstrip('_')
        adaname = naming.protect_keywords(adaname)

        if not isinherited:
            naming.add_cmethod(cname, "%s.%s" % (self.pkg.name, adaname))

        if ismethod:
            profile.add_self_param(
                self.pkg, self._subst["cname"], inherited=isinherited
            )

        # Binding provides own body that does not wrap
        # around generated body
        to_override = body and "%(auto)s" not in body

        local_vars = []
        subp_code = []

        if not is_import:
            # Prepare the Internal C function

            internal_call = []
            c_params = profile.c_params(local_vars, internal_call)

            internal_values = {}
            if self.is_gdk_event_subclass and ismethod:
                self.pkg.add_with("System", specs=False)
                for p in c_params:
                    if p.name.lower() == "self":
                        p.type = AdaType("System.Address", pkg=self.pkg, in_spec=False)
                        internal_values["self"] = "Get_Object (Self)"
                        break

            internal = Subprogram(
                name="Internal",
                returns=profile.returns,
                lang="ada->c",
                plist=c_params,
            ).import_c(cname)

            # Should we transform the return value into a parameter ?

            ret_as_param = gtkmethod.return_as_param()
            if ret_as_param is not None:
                profile.params.append(
                    Parameter(name=ret_as_param, type=profile.returns, mode="out")
                )
                profile.returns = None

            # Is this a function that takes a callback parameter ?

            cb = profile.callback_param_info()
            if cb is not None and not to_override:
                if ret_as_param:
                    # ??? We would need to change _callback_support to
                    # have additional code to set the return value. One
                    # issue is that the profile has already been changed
                    raise Exception(
                        "Cannot bind function with callback"
                        + " and return value as parameter: %s" % cname
                    )

                return self._callback_support(adaname, cname, profile, cb)

            execute = internal.call(
                in_pkg=self.pkg,
                extra_postcall="".join(internal_call),
                values=internal_values,
            )

            ret_stmt = profile._build_return_stmt(cname, execute)
            local_vars += execute.tmpvars
            subp_code = ret_stmt

        subp = profile.subprogram(
            name=adaname, showdoc=showdoc, local_vars=local_vars, code=subp_code
        )

        if is_import:
            subp.import_c(cname)
        else:
            subp.add_nested(internal)
            if body:
                subp.set_body("   " + body.strip() + "\n")

        # For ada_access_root types we keep access aliases in the namespace
        # root package (e.g. Gdk.Gdk_Display) while some signatures still use
        # access-to-record parameters (e.g. Gdk.Display.Gdk_Display_Record).
        # Add the record package to specs only when such parameters are
        # actually emitted, to avoid unnecessary circular dependencies.
        for param in subp.plist:
            ptype = param.type
            if (
                isinstance(ptype, GObject)
                and ptype.record_ada is not None
                and ptype.userecord
            ):
                self.pkg.add_with(
                    package_name(ptype.record_ada), specs=True, do_use=False
                )

        section.add(subp)
        return subp

    def _callback_support(
        self,
        adaname: str,
        cname: str,
        profile: SubprogramProfile,
        cbs: list[Parameter],
    ) -> Optional[Subprogram]:
        """Add support for a function with a callback parameter and user data.
        We generate multiple bindings for such a function:
        * One version that doesn't take a user_data. This looks like:
             type My_Callback is access function (Self, other_params);
             procedure Gtk_Func (Self : ...; Cb : My_Callback);

          since My_Callback doesn't have exactly the same profile as
          required by gtk+, we in fact go through an intermediate function
          in the body, to which we pass, as user_data, a pointer to the
          user's callback:

              function Internal_Callback (same_profile_as_c, user_data) is
                 User_Func : My_Callback := convert (user_data);
              begin
                 return User_Func (...);
              end Internal_Callback;
              pragma Convention (C, Internal_Callback);

         * Ideally we want to generate a generic package to which users
           can pass their own user data type. We then need to generate the
           proper Destroy callback that C will call to free that user data.

        :profile: is an instance of SubprogramProfile.
        :cname: is the name of the gtk+ C function.
        :adaname: is the name of the corresponding Ada function.
        :cbs: is a list of Parameter instances representing the callback
           parameters.
        """

        if len(cbs) > 1:
            print(f"No binding for {cname}: multiple callback parameters")
            return
        cb = cbs[0]

        def call_to_c(gtk_func: Subprogram, values, user_data_setup="", user_data_cleanup=""):
            """Implement the call to the C function.
            If the user passes a null callback, we always want to pass null
            to C rather than passing our Internal_Callback'Address.

            :param values: a dictionary of the parameters to pass to call().
            :return: the code for the Ada function's body
            """

            postcall_code: str = "".join(call)

            # Code if user data supplied
            data_call = gtk_func.call(in_pkg=self.pkg, extra_postcall=postcall_code, values=values)
            data_cbk_body = data_call.code()
            return_val = data_call.returnvar
            tmp_data = data_call.tmpvars
            # include user data setup and cleanup
            # strip() removes whitespace if user_data functions empty
            data_cbk = "\n".join([user_data_setup, data_cbk_body, user_data_cleanup]).strip()
            if return_val is not None:
                data_cbk += f"return {return_val};"
            if not cb.type.allow_none:
                return data_cbk, tmp_data

            values_if_null = copy.deepcopy(values)
            values_if_null[cb.name.lower()] = "System.Null_Address"
            if user_data is not None:
                values_if_null[user_data.lower()] = "System.Null_Address"
            null_cbk_data = gtk_func.call(in_pkg=self.pkg, extra_postcall=postcall_code, values=values_if_null)
            null_cbk = gtk_func.call_to_string(null_cbk_data, lang="ada->c").strip()

            return (
                """if %s = null then
   %s
else
   %s
end if;"""
                % (cb.name, null_cbk, data_cbk),
                tmp_data,
            )

        cbname = cb.type.param

        # Compute the name of the Ada type representing the user callback

        cb_type_name = naming.type(name=cb.type.ada, cname=cbname).ada
        funcname = base_name(cb_type_name)

        # GIR indices identify the callback's destroy notifier regardless of
        # its name. Fall back to naming conventions for unannotated APIs.
        destroy_param = profile.callback_destroy()
        destroy = (
            destroy_param.name.lower()
            if destroy_param is not None
            else profile.find_param(destroy_data_params)
        )

        # A generic C callback type such as GCallback has no fixed ABI.
        # Prefer a package-local GIR callback supplied by the overrides,
        # which describes the signature required by this context.
        cb_gir_node = next(
            (node for node in self.node.findall(ncallback)
             if naming.case(node.get(ctype_qname, "")) == cbname),
            None,
        )
        if cb_gir_node is None:
            try:
                cb_gir_node = self.gir.callbacks[cb.type.ada]
            except KeyError:
                raise Exception("No GIR node for %s in callback %s" % (cb.type.ada, cname))

        cbgtk = self.gtkpkg.get_method(cbname)

        cb_profile = SubprogramProfile.parse(cb_gir_node, gtkmethod=cbgtk, pkg=self.pkg)

        user_data = profile.callback_user_data()
        cb_user_data = cb_profile.find_param(user_data_params)
        if user_data is None and cb_user_data is not None:
            user_data = cb_user_data

        # Generate the access-to-subprogram type for the user callback, unless
        # we have already done so. This is the type that doesn't receive
        # user data.

        if cbname not in self.callbacks:
            self.callbacks.add(cbname)  # Prevent multiple generations

            section = self.pkg.section("Callbacks")

            if cb_user_data is None:
                print(f"callback has no user data: {cbname}")
                # If the C function has no user data, we do not know how to
                # generate a high-level binding, since we cannot go through an
                # intermediate C function that transforms the parameters into
                # their Ada equivalent.
                #
                # Instead, we just generate a low-level C callback passing
                # System.Address for widgets.

                nouser_cb_profile = copy.deepcopy(cb_profile)
                subp = nouser_cb_profile.subprogram(name="", lang="ada->c")
                section.add("\ntype %s is %s" % (funcname, subp.spec(pkg=self.pkg)))
                section.add("\npragma Convention (C, %s);" % funcname)

            else:
                # Generate a simpler version of the callback, without
                # user data, that the Ada applications can use

                nouser_cb_profile = copy.deepcopy(cb_profile)
                if destroy is None:
                    nouser_cb_profile.remove_param([cb_user_data])
                else:
                    nouser_cb_profile.remove_param([destroy, cb_user_data])
                subp = nouser_cb_profile.subprogram(name="")
                section.add("\ntype %s is %s" % (funcname, subp.spec(pkg=self.pkg)))

                # Generate a subprogram in the body to act as the C callback.
                # This subprogram is responsible for calling the user's
                # callback. In the call to the user's callback, we need to
                # convert the parameters from the C values to the
                # corresponding Ada values.

                self.pkg.add_with("Ada.Unchecked_Conversion", do_use=False, specs=False)
                section.add(
                    (
                        "function To_%s is new Ada.Unchecked_Conversion\n"
                        + "   (System.Address, %s);\n"
                    )
                    % (funcname, funcname),
                    in_spec=False,
                )
                section.add(
                    (
                        "function To_Address is new Ada.Unchecked_Conversion\n"
                        + "   (%s, System.Address);\n"
                    )
                    % (cb_type_name,),
                    in_spec=False,
                )

                manual = self.gtkpkg.get_method("Internal_%s" % funcname, True)
                ada_func = copy.deepcopy(subp)

                if ada_func.plist:
                    ada_func.name = "Func"
                else:
                    ada_func.name = "Func.all"

                ada_func_call = ada_func.call(in_pkg=self.pkg, lang="c->ada")

                if manual is None:
                    catch_exception = False
                    code = ada_func.call_to_string(ada_func_call, lang="c->ada")
                    if cb_profile.returns is None:
                        # free_on_completion already has exception handler
                        # and, for now, do not cover callbacks that return something
                        catch_exception = True
                        self.pkg.add_with("Gtkada.Bindings", specs=False)

                    body_cb = cb_profile.subprogram(
                        name="Internal_%s" % funcname,
                        local_vars=[
                            Local_Var(
                                "Func",
                                "constant %s" % funcname,
                                "To_%s (%s)" % (funcname, cb_user_data),
                            )
                        ]
                        + ada_func_call.tmpvars,
                        lang="c->ada",
                        code=code,
                        catch_exception=catch_exception,
                    )
                else:
                    body_cb = cb_profile.subprogram(
                        name="Internal_%s" % funcname,
                        lang="c->ada",
                    )
                    body_cb.set_body(manual.get_body())
                body_cb.convention = "C"
                body_cb.doc = []
                section.add(body_cb, in_spec=False)


        # The gtk C function, with all parameters.
        # This will be used to generate the "Internal" nested subprogram.

        local_vars = []
        call = []
        gtk_func_profile = copy.deepcopy(profile)

        if cb is not None:
            gtk_func_profile.replace_param(cb.name, "System.Address")

        if cb_user_data is not None:
            gtk_func_profile.replace_param(destroy, "System.Address")

        gtk_func = gtk_func_profile.subprogram(
            name=naming.case("C_%s" % cname), lang="ada->c"
        ).import_c(cname)

        # This function is shared both by the version without user_data and by
        # the generic package, so we need to put it directly in the package,
        # not a nested subprogram.

        self.pkg.section("").add(gtk_func, in_spec=False)

        # Create a version of the function without a user data.

        section = self.pkg.section("Methods")

        nouser_profile = copy.deepcopy(profile)

        if user_data is None:
            values = {
                destroy: "System.Null_Address",
                cb.name.lower(): "To_Address (%s)" % cb.name,
            }
        elif cb_user_data is None:
            values = {
                destroy: "System.Null_Address",
                cb.name.lower(): "Internal_%s'Address" % funcname,
                user_data.lower(): "To_Address (%s)" % cb.name,
            }
        else:
            if destroy is None:
                nouser_profile.remove_param([user_data])
            else:
                nouser_profile.remove_param([destroy, user_data])
            values = {
                destroy: "System.Null_Address",
                cb.name.lower(): "Internal_%s'Address" % funcname,
                user_data.lower(): "To_Address (%s)" % cb.name,
            }

        c_call = call_to_c(gtk_func, values)

        subp = nouser_profile.subprogram(
            name=adaname, local_vars=c_call[1], code=[c_call[0]]
        )
        section.add(subp)

        # Now create a generic package that will provide access to
        # user_data. The function can no longer be a primitive operation of the
        # object, since it is in a nested package.
        # If the callback has no user data, no generic package is needed.

        user_data2 = cb_profile.find_param(user_data_params)
        free_on_completion = (
            profile.callback_scope == "async"
            and profile.callback_destroy() is None
        )

        # If we have no "destroy" callback, any memory allocated by
        # Users.Build would be leaked unless the callback scope determines
        # when to release it. Keep the existing set of generic bindings;
        # some need their data only during the call, while async callbacks
        # release it on completion.
        bind_user_data = (
            profile.callback_destroy() is not None
            or "_for" in cname
            or cname
            in (
                "gtk_tree_view_map_expanded_rows",
                "pango_attributes_filter",
                "gdk_window_invalidate_maybe_recurse",
                "gtk_menu_popup",
            )
        )

        if user_data2 is not None and bind_user_data:
            self.pkg.add_with("Glib.Object", do_use=False, specs=False)

            pkg2 = Package(name="%s_User_Data" % adaname)
            section.add(pkg2)
            pkg2.formal_params = """type User_Data_Type (<>) is private;
      with procedure Destroy (Data : in out User_Data_Type) is null;"""

            sect2 = pkg2.section("")
            sect2.add(
                """package Users is new Glib.Object.User_Data_Closure
         (User_Data_Type, Destroy);""",
                in_spec=False,
            )

            sect2.add(
                (
                    "function To_%s is new Ada.Unchecked_Conversion\n"
                    + "   (System.Address, %s);\n"
                )
                % (funcname, funcname),
                in_spec=False,
            )
            sect2.add(
                (
                    "function To_Address is new Ada.Unchecked_Conversion\n"
                    + "   (%s, System.Address);\n"
                )
                % (funcname,),
                in_spec=False,
            )

            cb_profile2 = copy.deepcopy(cb_profile)
            cb_profile2.replace_param(user_data2, "User_Data_Type")
            cb2 = cb_profile2.subprogram(name="")
            sect2.add("\ntype %s is %s" % (funcname, cb2.spec(pkg=pkg2)))

            values = {user_data2.lower(): "D.Data.all"}
            user_cb = cb_profile2.subprogram(name="To_%s (D.Func)" % funcname)
            if free_on_completion:
                fr = f"Users.Free_Data ({user_data2});"
                user_cb_call = user_cb.call(
                    in_pkg=self.pkg,
                    lang="c->ada",
                    extra_postcall="".join(call)
                    + fr + " exception when E : others => "
                    + fr + " Process_Exception (E); end",
                    values=values,
                    extra_precall="begin\n"
                )
                indent = 6
            else:
                user_cb_call = user_cb.call(
                    in_pkg=self.pkg,
                    lang="c->ada",
                    extra_postcall="".join(call),
                    values=values,
                )
                indent = 3

            manual = self.gtkpkg.get_method("%s_User_Data.Internal_Cb" % adaname, True)
            catch_exception = False
            if manual is None:
                code = user_cb.call_to_string(user_cb_call, lang="c->ada")
                if not free_on_completion and cb_profile2.returns is None:
                    # free_on_completion already has exception handler
                    # and, for now, do not cover callbacks that return something
                    catch_exception = True
                    self.pkg.add_with("Gtkada.Bindings", specs=False)

                internal_cb = cb_profile.subprogram(
                    name="Internal_Cb",
                    local_vars=[
                        Local_Var(
                            "D",
                            "constant Users.Internal_Data_Access",
                            "Users.Convert (%s)" % user_data2,
                        )
                    ]
                    + user_cb_call.tmpvars,
                    convention="C",
                    lang="c->ada",
                    code=code,
                    indent=indent,
                    catch_exception=catch_exception,
                )
            else:
                internal_cb = cb_profile.subprogram(
                    name="Internal_Cb",
                    convention="C",
                    lang="c->ada",
                    indent=indent,
                )
                internal_cb.set_body(manual.get_body())
            sect2.add(internal_cb, in_spec=False)

            values = {
                destroy: "Users.Free_Data'Address",
                cb.name.lower(): "%s'Address" % internal_cb.name,
                user_data.lower(): "D",
            }

            full_profile = copy.deepcopy(profile)
            full_profile.set_class_wide()
            if destroy is not None:
                full_profile.remove_param([destroy])
            user_cb_type = cb.type.copy()
            user_cb_type.set_ada_name(funcname)
            full_profile.replace_param(cb.name, user_cb_type)
            full_profile.replace_param(user_data, "User_Data_Type")

            if profile.callback_destroy() is None and not free_on_completion:
                c_call = call_to_c(
                    gtk_func,
                    values,
                    user_data_setup="D := Users.Build (To_Address (%s), %s);"
                    % (cb.name, user_data),
                    user_data_cleanup="Users.Free_Data (D);",
                )
            else:
                c_call = call_to_c(
                    gtk_func,
                    values,
                    user_data_setup="D := Users.Build (To_Address (%s), %s);"
                    % (cb.name, user_data),
                )

            subp2 = full_profile.subprogram(
                name=adaname,
                local_vars=c_call[1] + [Local_Var("D", "System.Address")],
                code=[c_call[0]],
            )
            sect2.add(subp2)

        return subp

    def _constructors(self):
        """Iterate every ``<constructor>`` node attached to this class
        and emit the matching Ada ``Gtk_New`` (or ``Gdk_New`` /
        ``G_New``) procedures and functions via
        :meth:`_handle_constructor`. Skips constructors that the
        TOML override disables, and varargs constructors that lack
        an explicit override.
        """
        n = QName(uri, "constructor").text
        for c in self.node.findall(n):
            cname = c.get(cidentifier)
            gtkmethod = self.gtkpkg.get_method(cname=cname)
            if not gtkmethod.bind():
                naming.add_cmethod(
                    cname, gtkmethod.ada_name() or cname
                )  # Avoid warning
                continue

            profile = SubprogramProfile.parse(
                node=c, gtkmethod=gtkmethod, pkg=self.pkg, ignore_return=True
            )
            if profile.has_varargs() and gtkmethod.get_param("varargs").node is None:

                naming.add_cmethod(cname, cname)  # Avoid warning later on.
                print(f"No binding for {cname}: varargs")
                continue

            self._handle_constructor(
                c, gtkmethod=gtkmethod, cname=cname, profile=profile
            )

    def _handle_constructor(
        self,
        c: GIRNode,
        cname: str,
        gtkmethod: GtkAdaMethod,
        profile: SubprogramProfile,
    ):
        """Emit the Ada constructors for a single GIR ``<constructor>``
        node. For ``GObject``-derived types we emit a ``Gtk_New``
        procedure plus an ``Initialize`` primitive, and for
        boxed/proxy types a single ``Gtk_New`` procedure. In every
        case we also emit the equivalent function form (named
        ``<Type>_<Suffix>``). Constructors marked ``polymorphic`` in the
        TOML look up the returned pointer's Ada wrapper, so that it has
        the Ada type of the object C returned, and get no ``Initialize``.
        """

        def to_constructor(
            name: str,
            profile: SubprogramProfile,
            internal: CodeCall,
            extra_params: list[Parameter] = [],
            extra_locals: list[Local_Var] = [],
            returns: Optional[CType] = None,
            selfname: str = "Self",
            guard: str = "",
            extra_doc: str = "",
            polymorphic: bool = False,
        ) -> Subprogram:
            """
            Build constructor with necessary checks and overrides
            """

            # Override return type so _wrap_var_return picks it up
            new_profile = copy.deepcopy(profile)
            new_profile.params = extra_params + (new_profile.params or [])
            if extra_doc != "":
                new_profile.doc += ["\n" + extra_doc]
            new_profile.returns = returns
            if isinstance(returns, AdaType):
                # Override Python class so that _build_return_stmt can parse
                if self.is_gobject:
                    new_profile.returns = GObject(returns.ada)
                elif self.is_proxy or self.is_boxed:
                    new_profile.returns = Proxy(returns.ada)
                elif self.is_interface:
                    new_profile.returns = Interface(returns.ada)

            # Define object init
            constructor = ""
            if internal.returnvar:
                if self.is_gobject and not polymorphic:
                    constructor = "Set_Object (%s, %s);" % (
                        selfname,
                        internal.returnvar,
                    )
                elif self.is_gobject:
                    # A polymorphic constructor may return a subtype (or an
                    # existing singleton). Use the same wrapper lookup as
                    # ordinary GObject-valued functions, rather than
                    # attaching the pointer to a newly allocated base record.
                    conversion = GObject(selftypename).convert_from_c()
                    extra_locals = extra_locals + conversion.tmp_vars
                    constructor = "%s := %s;" % (
                        selfname,
                        conversion.conversion % {"var": internal.returnvar},
                    )
                elif self.is_boxed:
                    constructor = "%s.Set_Object (%s);" % (selfname, internal.returnvar)
                else:
                    constructor = "%s := %s;" % (selfname, internal.returnvar)

            # Wire up calls
            body = internal.precall
            if internal.call is not None:
                body.append(internal.call.rstrip(";") + ";")
            body += internal.postcall

            # Do we set Self through assignment or return?
            if constructor:
                body += new_profile._wrap_stmt(constructor)
                if polymorphic and new_profile.throws:
                    body += new_profile._wrap_stmt(
                        "%s := null;" % selfname, success=False
                    )
            elif new_profile.throws:
                null_val = 'null'
                if 'null_name' in self._subst:
                    null_val = self._subst['null_name']
                null_asmt = [
                    f'{selfname}.Deallocate;',
                    f'{selfname} := {null_val};']
                
                body += new_profile._wrap_stmt('\n'.join(null_asmt), success=False)

            if guard and body:
                body = ["if %s then" % guard] + body + ["end if;"]

            body += internal.freecall

            if new_profile.returns:
                body += new_profile._wrap_var_return(
                    internal, new_profile.returns, selfname
                )

            # Initialize is a no-op for an existing object, but its
            # out error parameter must still have a defined value
            # UNLESS it will be propagated to another function that sets it
            if new_profile.throws and 'Acc_Error' in ''.join(body):
                body.insert(0, "Error := null;")

            subp = Subprogram(
                name=name,
                code=body,
                plist=new_profile.params,
                local_vars=extra_locals + internal.tmpvars,
                returns=returns,
                doc=new_profile.doc,
            )
            return subp

        assert isinstance(profile, SubprogramProfile)

        section = self.pkg.section("Constructors")
        name = c.get("name").title()

        assert profile.params is not None, "No profile defined for %s" % cname

        format_params = ", ".join(p.name for p in profile.params)
        if format_params:
            self._subst["internal_params"] = " (%s)" % format_params
            format_params = ", " + format_params
            self._subst["params"] = format_params
        else:
            self._subst["params"] = ""
            self._subst["internal_params"] = ""

        selftypename = "%(typename)s" % self._subst
        if self.is_gobject or self.is_boxed:
            profile.returns = AdaType("System.Address", pkg=self.pkg, in_spec=False)
        else:
            profile.returns = AdaType(
                selftypename, pkg=self.pkg, in_spec=False
            )

        local_vars = []
        code = []
        internal = Subprogram(
            name="Internal",
            lang="ada->c",
            plist=profile.c_params(local_vars, code),
            returns=profile.returns,
        ).import_c(cname)

        call: CodeCall = internal.call(in_pkg=self.pkg, extra_postcall="".join(code))
        assert call.returnvar is not None, "A function"

        gtk_new_prefix = "Gtk_New"

        adaname = gtkmethod.ada_name()
        if not adaname:
            if cname.startswith("gdk_") or cname.startswith("pango_"):
                gtk_new_prefix = "Gdk_New"
                adaname = "Gdk_%s" % name  # e.g.  Gdk_New
            elif cname.startswith("g_"):
                gtk_new_prefix = "G_New"
                adaname = "G_%s" % name  # e.g.  G_New
            else:
                adaname = "Gtk_%s" % name  # e.g.  Gtk_New

        selfname = gtkmethod.get_param("self").ada_name() or "Self"

        if self.is_gobject:
            selftype = "%(typename)s_Record'Class" % self._subst
        else:
            selftype = selftypename

        # Get_User_Data only handles GObjects. Fundamental types (render
        # nodes and expressions) go through the GObject path below, but
        # cannot use it.
        polymorphic = gtkmethod.is_polymorphic()
        if polymorphic and (not self.is_gobject or self.is_parent_fundamental):
            raise Exception(
                "%s: only GObject constructors can be polymorphic" % cname
            )

        if self.is_gobject:
            # Three constructors (no Initialize if polymorphic):
            #   procedure Initialize...
            #   procedure G/Gtk/Gdk_New
            #   function [typename]_New
            filtered_params = [p for p in profile.params if p.ada_binding]
            profile.params = filtered_params

            # Initialize wraps around the underlying C constructor
            initialize_name = adaname.replace(
                gtk_new_prefix, "%s.Initialize" % self.pkg.name
            )
            initialize_params = [
                Parameter(
                    name=selfname,
                    type=AdaType(selftype, pkg=self.pkg, in_spec=True),
                    mode="not null access",
                )
            ]
            init_doc: str = (
                base_name(initialize_name)
                + " does nothing if the object was already"
                + " created with another call to Initialize* or G_New."
            )
            initialize = to_constructor(
                name=initialize_name,
                selfname=selfname,
                profile=profile,
                internal=call,
                extra_params=initialize_params,
                extra_locals=local_vars,
                guard="not %s.Is_Created" % selfname,
                extra_doc=init_doc
            ).add_nested(internal)

            # A polymorphic constructor calls C directly, then looks up the
            # result's Ada wrapper. Others allocate a record of this type
            # and pass it to Initialize.
            if polymorphic:
                new_call = internal.call(in_pkg=self.pkg, extra_postcall="".join(code))
                new_locals = local_vars
            else:
                call = initialize.call(in_pkg=self.pkg)
                assert call.returnvar is None, "This is a procedure"
                allocation = selfname + " := new %(typename)s_Record;" % self._subst
                new_call = call._replace(precall=call.precall + [allocation])
                new_locals = []

            # procedure gtk_new (Self : out ...)
            naming.add_cmethod(cname, "%s.%s" % (self.pkg.name, adaname))
            gtk_new = to_constructor(
                name=adaname,
                selfname=selfname,
                profile=profile,
                internal=new_call,
                extra_params=[
                    Parameter(
                        name=selfname,
                        type=GObject(selftypename),
                        mode="out",
                    )
                ],
                extra_locals=new_locals,
                polymorphic=polymorphic,
            )
            if polymorphic:
                gtk_new.add_nested(internal)
            section.add(gtk_new)

            # No Initialize for a polymorphic constructor: it may return a
            # singleton, and attaching that to the caller's record would
            # free the singleton's existing Ada wrapper, or give it the
            # caller's tag for good.
            if not polymorphic:
                section.add(initialize)

            # function gtk_new, built the same way as the procedure
            if polymorphic:
                new_call = internal.call(in_pkg=self.pkg, extra_postcall="".join(code))
                new_locals = local_vars + [Local_Var(selfname, selftypename)]
            else:
                new_call = call
                new_locals = [Local_Var(
                    selfname,
                    selftypename,
                    "new %(typename)s_Record" % self._subst,
                    constant=not profile.throws,
                )]
            gtk_new = to_constructor(
                name="%s_%s" % (selftypename, name),
                selfname=selfname,
                profile=profile,
                internal=new_call,
                returns=AdaType(selftypename, in_spec=True, pkg=self.pkg),
                extra_locals=new_locals,
                polymorphic=polymorphic,
            )
            if polymorphic:
                gtk_new.add_nested(internal)
            section.add(gtk_new)

        elif self.is_boxed:
            # Two constructors:
            #   procedure G/Gtk/Gdk_New
            #   function [typename]_New

            gtk_new = to_constructor(
                name=adaname,
                selfname=selfname,
                profile=profile,
                internal=call,
                extra_params=[
                    Parameter(
                        name=selfname,
                        type=AdaType(
                            selftypename, pkg=self.pkg, in_spec=True
                        ),
                        mode="out",
                    )
                ],
                extra_locals=local_vars,
            )
            gtk_new.add_nested(internal)
            section.add(gtk_new)

            # Now as a function
            local_vars.append (Local_Var(selfname, selftypename))
            boxed_call = internal.call(in_pkg=self.pkg, extra_postcall="".join(code))

            func_gtk_new = to_constructor(
                name="%s_%s" % (selftypename, name),
                selfname=selfname,
                profile=profile,
                internal=boxed_call,
                returns=AdaType(selftypename, pkg=self.pkg, in_spec=True),
                extra_locals=local_vars,
            )
            func_gtk_new.add_nested(internal)
            section.add(func_gtk_new)

        else:

            proxy_call = internal.call(
                in_pkg=self.pkg,
                extra_postcall="".join(code))

            # likely a Proxy
            gtk_new = to_constructor(
                name=adaname,
                selfname=selfname,
                profile=profile,
                internal=proxy_call,
                extra_params=[
                    Parameter(
                        name=selfname,
                        type=AdaType(
                            selftypename, pkg=self.pkg, in_spec=True
                        ),
                        mode="out",
                    )
                ],
                extra_locals=local_vars,
            )
            gtk_new.add_nested(internal)
            section.add(gtk_new)

            proxy_call = internal.call(
                in_pkg=self.pkg,
                extra_postcall="".join(code))

            # Now as a function
            gtk_new = to_constructor(
                name="%s_%s" % (selftypename, name),
                selfname=selfname,
                returns=AdaType(
                    selftypename,
                    pkg=self.pkg,
                    in_spec=True),
                profile=profile,
                internal=proxy_call,
                extra_locals=local_vars + [Local_Var(selfname, selftypename)],
            )
            gtk_new.add_nested(internal)
            section.add(gtk_new)

    def _methods(self):
        """Bind every GIR ``<method>`` of this class as an Ada
        primitive operation in the ``Methods`` section.
        """
        all = self.node.findall(nmethod)
        if all is not None:
            section = self.pkg.section("Methods")
            for c in all:
                self._handle_function(section, c, ismethod=True)

    def _functions(self):
        """Bind every GIR ``<function>`` (non-method class-level
        function) into the ``Functions`` section.
        """
        all = self.node.findall(nfunction)
        if all is not None:
            section = self.pkg.section("Functions")
            for c in all:
                self._handle_function(section, c)

    def _virtual_methods(self):
        """Emit one ``Virtual_<Method>`` access-to-subprogram type per
        GIR ``<virtual-method>`` node, plus the matching ``Set_*``
        helper imported from a hand-rolled C trampoline. The C
        trampoline is appended to ``self.gir.ccode`` and will end
        up in the ``--c-output`` file.
        """
        all = self.node.findall(nvirtualmethod)
        has_iface = False

        if all is not None:
            ifacename = base_name(self.name)
            info = ""

            for c in all:
                if not self.gtkpkg.bind_virtual_method(
                    c.get("name"), default=self.is_interface
                ):
                    continue

                gtkmethod = self.gtkpkg.get_method(cname=c.get("name"))
                basename = gtkmethod.ada_name() or c.get("name").title()
                adaname = "Virtual_%s" % basename

                if not has_iface:
                    has_iface = True
                    section = self.pkg.section("Virtual Methods")

                info += """
   procedure Set_%(basename)s
      (Self    : %(type)s;
       Handler : %(adaname)s);
   pragma Import (C, Set_%(basename)s, "gtkada_%(ifacename)s_set_%(method)s");
""" % {
                    "basename": basename,
                    "type": (
                        "%s_Interface_Descr" % ifacename
                        if self.is_interface
                        else "Glib.Object.GObject_Class"
                    ),
                    "adaname": adaname,
                    "ifacename": ifacename,
                    "method": basename.lower(),
                }

                c_iface = "%s%s" % (
                    self.identifier_prefix,
                    self.node.get(glib_type_struct),
                )

                self.gir.ccode += """
void gtkada_%(type)s_set_%(method)s(%(iface)s* iface, void* handler) {
    iface->%(field)s = handler;
}
""" % {
                    "type": ifacename,
                    "method": basename.lower(),
                    "iface": c_iface,
                    "field": c.get("name"),
                }

                # NOTE: we deliberately parse the profile with ``pkg=None``.
                # ``SubprogramProfile.parse`` (via ``naming.type`` and
                # ``AdaType.__init__``) otherwise *eagerly* adds a with
                # clause for each parameter/return type to the package
                # being generated. But the subprogram we are about to
                # emit is an access-to-subprogram with ``lang="ada->c"``,
                # so the profile is rendered in C-side form (GObject
                # returns/params become ``System.Address``, etc.) and
                # the Ada-side packages are not actually referenced.
                # Adding those withs would create spurious dependencies
                # -- e.g. ``Gtk.Accessible_Hypertext`` would with-clause
                # ``Gtk.Accessible_Hyperlink`` just because the GIR
                # ``get_link`` virtual method returns a Hyperlink,
                # closing a circular dependency since the Hyperlink
                # package legitimately withs the Hypertext one.
                #
                # ``add_withs_for_subprogram`` below is the deferred
                # mechanism that adds only the withs the rendered
                # profile actually needs for the given lang.
                profile = SubprogramProfile.parse(node=c, gtkmethod=gtkmethod, pkg=None)
                profile.add_self_param(
                    pkg=self.pkg,
                    own_cname=self._subst["cname"],
                    inherited=False,
                )
                subp = profile.subprogram(
                    name=adaname, lang="ada->c", convention="C", showdoc=True
                )
                section.add(
                    "\ntype %s is %s" % (adaname, subp.spec(pkg=self.pkg, as_type=True))
                )
                subp.add_withs_for_subprogram(pkg=self.pkg, in_specs=True)

        if has_iface:
            info = (
                "subtype %s_Interface_Descr is " % ifacename
                + "Glib.Object.Interface_Description;\n"
                + info
                + "--  See Glib.Object.Add_Interface\n"
            )
            section.add(info)
            self.pkg.add_with("Glib.Object")

    def _globals(self):
        """Bind the namespace functions or type constructors listed in this
        package's ``[[Pkg.function]]`` TOML entries as top-level functions.
        """
        funcs = self.gtkpkg.get_global_functions()  # List of binding.toml entries
        if funcs:
            section = self.pkg.section("Functions")  # Make sure section exists
            for f in funcs:
                c = self.gir.globals.get_function(f.cname())  # Node in gir file
                self._handle_function(section, c, gtkmethod=f)

    def _method_get_type(self):
        """Emit the ``Get_Type`` function and (for ``GObject``-derived
        classes) the matching ``Type_Conversion_*`` instantiation
        that registers the Ada tag with the GLib type system.
        """

        n = self.node.get(ggettype)
        if n is not None:
            section = self.pkg.section("Constructors")

            gtkmethod = self.gtkpkg.get_method(cname=n)
            if not gtkmethod.bind():
                return

            self.pkg.add_with("Glib")
            get_type_name = gtkmethod.ada_name() or "Get_Type"
            section.add(
                Subprogram(
                    name=get_type_name,
                    doc=gtkmethod.get_doc(default=""),
                    returns=AdaType("Glib.GType", pkg=self.pkg, in_spec=True),
                ).import_c(n)
            )

            if (
                not self.gtktype.is_subtype()
                and not self.is_interface
                and self.is_gobject
                and self._subst["parent"] is not None
                and not self.is_gdk_event_subclass
                and not self.is_parent_fundamental
            ):

                self.pkg.add_with("Glib.Type_Conversion_Hooks", specs=False)

                self._subst["get_type"] = get_type_name

                section.add(
                    (
                        "package Type_Conversion_%(typename)s is new"
                        + " Glib.Type_Conversion_Hooks.Hook_Registrator\n"
                        + "   (%(get_type)s'Access, %(typename)s_Record);\n"
                        + "pragma Unreferenced (Type_Conversion_%(typename)s);"
                        ""
                    )
                    % self._subst,
                    in_spec=False,
                )

    def _get_c_type(self, node: GIRNode) -> Optional[str]:
        t = node.find(ntype)
        if t is not None:
            return t.get(ctype_qname)
        return None

    def _fields(self):
        """Bind every GIR ``<field>`` of this class as a pair of
        ``Get_<Field>`` / ``Set_<Field>`` Ada subprograms backed by
        a hand-rolled C accessor appended to ``self.gir.ccode``.
        Fields are opt-in: they are only emitted when the matching
        ``gtkada_<ctype>_get_<name>`` method has ``bind = true`` in
        the TOML override.
        """
        fields = self.node.findall(nfield)
        if fields:
            section = self.pkg.section("Fields")
            for f in fields:
                name = f.get("name")

                # Getter

                if f.get("readable", "1") != "0":
                    cname = "gtkada_%(cname)s_get_%(name)s" % {
                        "cname": self._subst["cname"],
                        "name": name,
                    }
                    gtkmethod = self.gtkpkg.get_method(cname=cname)
                    if gtkmethod.bind(default="false"):
                        profile = SubprogramProfile.parse(
                            node=f, gtkmethod=gtkmethod, pkg=self.pkg
                        )
                        func = self._handle_function_internal(
                            section,
                            node=f,
                            cname=cname,
                            adaname="Get_%s" % name,
                            ismethod=True,
                            profile=profile,
                            gtkmethod=gtkmethod,
                        )

                        if func is not None:
                            ctype = self._get_c_type(f)
                            if ctype is None:
                                continue

                            self.gir.ccode += """
%(ctype)s %(cname)s (%(self)s* self) {
    return self->%(name)s;
}
""" % {
                                "ctype": ctype,
                                "cname": cname,
                                "self": self.ctype,
                                "name": name,
                            }

                # Setter

                if f.get("writable", "1") != "0":
                    cname = "gtkada_%(cname)s_set_%(name)s" % {
                        "cname": self._subst["cname"],
                        "name": name,
                    }
                    gtkmethod = self.gtkpkg.get_method(cname=cname)
                    if gtkmethod.bind("false"):
                        profile = SubprogramProfile.setter(node=f, pkg=self.pkg)
                        func = self._handle_function_internal(
                            section,
                            node=f,
                            cname=cname,
                            adaname="Set_%s" % name,
                            ismethod=True,
                            gtkmethod=gtkmethod,
                            profile=profile,
                        )

                        if func is not None:
                            ctype = self._get_c_type(f)
                            if ctype is None:
                                continue

                            self.gir.ccode += """
void %(cname)s (%(self)s* self, %(ctype)s val) {
    self->%(name)s = val;
}
""" % {
                                "ctype": ctype,
                                "cname": cname,
                                "self": self.ctype,
                                "name": name,
                            }

    def _properties(self):
        """Emit one ``<Name>_Property`` constant per GIR ``<property>``
        in the ``Properties`` section. The actual Build call is
        deferred to the package's private part to avoid freezing
        issues. Properties whose type we cannot map are still
        declared, but as ``Property_String`` with an
        ``Unknown type:`` comment.
        """
        n = QName(uri, "property")

        props = list(self.node.findall(n.text))
        if props is not None:
            adaprops = []
            for p in props:
                if not self.gtkpkg.get_property(cname=p.get("name")).bind():
                    continue

                flags = []
                if p.get("readable", "1") != "0":
                    flags.append("read")
                if p.get("writable", "1") != "0":
                    flags.append("write")

                # Do not provide a "pkg=self.pkg" parameter, since we do
                # not want to generate a with for the actual property type
                # (for instance a Gtk_Cell_Area), just for the actual type
                # (Property_Object).

                tp = _get_type(p)
                if isinstance (tp, Fundamental):
                    # do not crate property for fundamental class for now
                    continue

                tp.userecord = False
                ptype = tp.as_property()
                if ptype:
                    pkg = ptype[: ptype.rfind(".")]
                    if pkg:
                        self.pkg.add_with(pkg)
                else:
                    section = self.pkg.section("Properties")
                    section.add(
                        (
                            "   %(name)s_Property : constant "
                            + "Glib.Properties.Property_String :=\n"
                            + '      Glib.Properties.Build ("%(cname)s");'
                            + "  --  Unknown type: %(type)s"
                        )
                        % {
                            "name": naming.case(p.get("name")),
                            "type": (
                                p.find(ntype).get("name")
                                if p.find(ntype) is not None
                                else "unspecified"
                            ),
                            "cname": p.get("name"),
                        }
                    )
                    self.pkg.add_with("Glib.Properties")
                    continue

                adaprops.append(
                    {
                        "cname": p.get("name"),
                        "name": naming.case(p.get("name")),
                        "flags": "-".join(flags),
                        "doc": _get_clean_doc(p),
                        "pkg": pkg,
                        "ptype": ptype,
                        "type": tp.as_ada_param(self.pkg),
                    }
                )

            if adaprops:
                section = self.pkg.section("Properties")
                section.add_comment(
                    """The following properties are defined for this widget.
See Glib.Properties for more information on properties)"""
                )

                adaprops.sort(key=lambda x: x["name"])

                for p in adaprops:
                    prop_str = "   %(name)s_Property : constant %(ptype)s;" % p
                    if not section.add(prop_str):
                        continue

                    # Only display the type if it isn't obvious from the actual
                    # type of the property.
                    if p["type"] not in (
                        "Boolean",
                        "UTF8_String",
                        "Gfloat",
                        "Glib.Gint",
                        "Guint",
                    ) and not p["type"].startswith("Gtk.Enums."):
                        section.add(Code("Type:  %(type)s" % p, iscomment=True))

                    if p["flags"] != "read-write":
                        section.add(Code("Flags: %(flags)s" % p, iscomment=True))
                    if p["doc"]:
                        section.add(Code("%s" % p["doc"], iscomment=True))

                    d = "   %(name)s_Property : constant %(ptype)s" % p
                    self.pkg.add_private(
                        d + ' :=\n     %(pkg)s.Build ("%(cname)s");' % p
                    )

    def _compute_marshaller_suffix(self, selftype: CType, profile: SubprogramProfile) -> str:
        """Computes the suffix for the connect and marshallers types based on
        the profile of the signal.
        """
        # Hidden parameters still occupy GValues. Keep them in the signature
        # so that different C layouts do not share a marshaller just because
        # their visible Ada callback profiles match.
        return "_".join(
            [base_name(selftype.ada)]
            + [
                base_name(p.type.ada) + ("_Or_Null" if p.type.allow_none else "")
                for p in profile.params
            ]
            + [base_name(profile.returns.ada) if profile.returns else "Void"]
        )

    def _marshall_gvalue(self, profile: SubprogramProfile) -> tuple[list[Local_Var], str]:
        """Return the arguments to parse to an Ada callback, after extracting
        them from a GValue. Returns a list of local variables for the
        marshaller, and its body
        """
        call_params = []
        marsh_local = []
        params_node = profile.node.find(nparams)
        param_nodes = [] if params_node is None else params_node.findall(nparam)
        for index, p in enumerate(profile.params):
            # Keep the original GValue indices even when an Ada profile
            # omits a C array's length parameter.
            if not p.ada_binding:
                continue

            array = param_nodes[index].find(narray)
            if (
                array is not None
                and array.get("length") is not None
                and not isinstance(p.type, UTF8_List)
                and p.mode == "in"
            ):
                # A TOML type override can select a C-compatible Ada array.
                # Its bounds come from the GIR length parameter, which is
                # another GValue, not from the pointer to the elements.
                length_index = int(array.get("length"))
                length_type = base_name(profile.params[length_index].type.ada)
                array_type = p.type.as_ada_param(self.pkg)
                tmp = "Tmp_%s" % p.name
                marsh_local.append(
                    Local_Var(
                        tmp,
                        "%s (1 .. Natural (Unchecked_To_%s (Params, %d)))"
                        % (array_type, length_type, length_index + 1),
                        constant=True,
                        address="Unchecked_To_Address (Params, %d)" % (index + 1),
                    )
                )
                call_params.append(tmp)
            elif isinstance(p.type, Tagged):
                call_params.append(
                    "%s.From_Object (Unchecked_To_Address (Params, %d))"
                    % (package_name(p.type.ada), index + 1)
                )
            elif isinstance(p.type, Interface):
                call_params.append(
                    "%s (Unchecked_To_Interface (Params, %d))" % (p.type.ada, index + 1)
                )
            elif isinstance(p.type, GObject):
                if p.type.ada != "Glib.Object.GObject":
                    call_params.append(
                        "%s (Unchecked_To_Object (Params, %d))"
                        % (p.type.ada, index + 1)
                    )
                else:
                    call_params.append(
                        "Unchecked_To_Object (Params, %d)" % (index + 1,)
                    )
            else:
                if p.mode in ("out", "in out"):
                    # An access value is not a legal actual for an "out" or
                    # "in out" formal, so dereference it. Ptr.all is a
                    # variable, and for "in out" it also reads the incoming
                    # value.
                    call_params.append(
                        "Unchecked_To_%s_Access (Params, %d).all"
                        % (base_name(p.type.ada), index + 1)
                    )
                elif p.mode != "in":
                    call_params.append(
                        "Unchecked_To_%s_Access (Params, %d)"
                        % (base_name(p.type.ada), index + 1)
                    )
                else:
                    call_params.append(
                        "Unchecked_To_%s (Params, %d)"
                        % (base_name(p.type.ada), index + 1)
                    )

        if call_params:
            call = "H (Obj, %s)" % ", ".join(call_params)
        else:
            call = "H (Obj)"

        if profile.returns is None:
            marsh_body = "%s;" % call
            marsh_body += "exception when E : others => Process_Exception (E);"

        else:
            # Initializers are outside their own subprogram's exception
            # handler: declare the result without one and assign it in the
            # protected statements, so that the marshaller catches failures
            # in the callback and in its result conversion. Set_Value only
            # accepts scalars and pointers, which are all definite types.
            if isinstance(profile.returns, GObject):
                # A GObject result must reach the GValue as the C object
                # pointer, not as the Ada access value that designates its
                # wrapper. It must also stay nullable: returning NULL is how a
                # handler declines to provide an object (GIR nullable="1"),
                # and "not null access" would raise Constraint_Error before the
                # value was ever stored.
                self.pkg.add_with("Glib.Object", specs=False, do_use=False)
                marsh_local.append(Local_Var("V", "System.Address", aliased=True))
                call = "Glib.Object.Get_Object_Or_Null (%s)" % call
            else:
                marsh_local.append(Local_Var("V", profile.returns, aliased=True))

            # Reset the GValue to its type's default, even if another handler
            # has already written a result. No uninitialized Ada value is read.
            marsh_body = (
                "V := %s;\n"
                "Set_Value (Return_Value, V'Address);\n"
                "exception when E : others =>\n"
                "Set_Value (Return_Value, System.Null_Address);\n"
                "Process_Exception (E);" % call
            )

        return marsh_local, marsh_body

    def _generate_slot_marshaller(
        self, section: Section, selftype: CType, node: GIRNode, gtkmethod: GtkAdaMethod
    ) -> tuple[str, Subprogram]:
        """Generate connect+marshaller when connect takes a slot object. These
        procedure are independent of the specific widget, and can be shared.
        Writes the generated code to section.
        Returns the handler type name and the generated marshaller.
        """

        pkg = self.pkg
        existing_marshallers = self.__marshallers

        profile = SubprogramProfile.parse(node=node, gtkmethod=gtkmethod, pkg=pkg)

        callback_selftype = GObject(
            "Glib.Object.GObject", classwide=True, allow_none=True
        )

        name_suffix = self._compute_marshaller_suffix(callback_selftype, profile)
        slot_name = "Cb_%s" % name_suffix
        marshname = "Marsh_%s" % name_suffix

        callback = Subprogram(
            name="",
            plist=[Parameter(name="Self", type=callback_selftype)]
            + [p for p in profile.params if p.ada_binding],
            code=["null"],
            allow_none=False,
            returns=profile.returns,
        )

        if slot_name not in existing_marshallers:
            existing_marshallers.add(slot_name)

            slot_handler_type = "type %s is %s;" % (
                slot_name,
                callback.profile(pkg=pkg, maxlen=69, indent="      "),
            )
            section.add(Code(slot_handler_type), in_spec=True)

            section.add(
                Code(
                    """function Cb_To_Address is new Ada.Unchecked_Conversion
   (%s, System.Address);
function Address_To_Cb is new Ada.Unchecked_Conversion
   (System.Address, %s);
"""
                    % (slot_name, slot_name)
                ),
                in_spec=False,
            )

            if isinstance(selftype, Interface):
                obj_in_body = "Glib.Types.GType_Interface (Object)"
            else:
                obj_in_body = "Object"

            connect_slot_body = """
      Unchecked_Do_Signal_Connect
        (Object      => %s,
         C_Name      => C_Name,
         Marshaller  => %s'Access,
         Handler     => Cb_To_Address (Handler),  --  Set in the closure
         Slot_Object => Slot,
         After       => After)""" % (
                obj_in_body,
                marshname,
            )

            marsh_local, marsh_body = self._marshall_gvalue(profile)

            connect_slot = Subprogram(
                name="Connect_Slot",
                plist=[
                    Parameter("Object", selftype),
                    Parameter("C_Name", "Glib.Signal_Name"),
                    Parameter("Handler", slot_name),
                    Parameter("After", "Boolean"),
                    Parameter(
                        "Slot",
                        GObject("Glib.Object.GObject", allow_none=True, classwide=True),
                        default="null",
                    ),
                ],
                code=[connect_slot_body],
            )
            section.add(connect_slot, in_spec=False)

            addr_to_obj = "Glib.Object.Convert (Get_Data (Closure))"

            marsh = Subprogram(
                name=marshname,
                plist=[
                    Parameter("Closure", "GClosure"),
                    Parameter("Return_Value", "Glib.Values.GValue"),
                    Parameter("N_Params", "Glib.Guint"),
                    Parameter("Params", "Glib.Values.C_GValues"),
                    Parameter("Invocation_Hint", "System.Address"),
                    Parameter("User_Data", "System.Address"),
                ],
                local_vars=[
                    Local_Var(
                        "H",
                        "constant %s" % slot_name,
                        "Address_To_Cb (Get_Callback (Closure))",
                    ),
                    Local_Var(
                        "Obj", "Glib.Object.GObject", constant=True, default=addr_to_obj
                    ),
                ]
                + marsh_local,
                convention="C",
                code=[marsh_body],
            )
            section.add(marsh, in_spec=False)

        return slot_name, callback

    def _generate_marshaller(
        self, section: Section, selftype: CType, node: GIRNode, gtkmethod: GtkAdaMethod
    ) -> tuple[str, Subprogram, SubprogramProfile]:
        """Generate, if needed, a connect+marshaller for signals with this
        profile.
        Returns the name of the type that contains the subprogram profile
        """

        profile = SubprogramProfile.parse(
            node=node, gtkmethod=gtkmethod, pkg=self.pkg if gtkmethod.bind() else None
        )

        name_suffix = self._compute_marshaller_suffix(selftype, profile)
        marshname = "Marsh_%s" % name_suffix
        name = "Cb_%s" % name_suffix

        callback = Subprogram(
            name="",
            plist=[Parameter(name="Self", type=selftype)]
            + [p for p in profile.params if p.ada_binding],
            code=["null"],
            allow_none=False,
            returns=profile.returns,
        )

        if gtkmethod.bind() and name not in self.__marshallers:
            self.__marshallers.add(name)

            handler_type = "type %s is %s;" % (
                name,
                callback.profile(pkg=self.pkg, maxlen=69, indent="      "),
            )
            section.add(Code(handler_type), in_spec=True)

            section.add(
                Code(
                    """function Cb_To_Address is new Ada.Unchecked_Conversion
   (%s, System.Address);
function Address_To_Cb is new Ada.Unchecked_Conversion
   (System.Address, %s);
"""
                    % (name, name)
                ),
                in_spec=False,
            )

            if isinstance(selftype, Interface):
                obj_in_body = "Glib.Types.GType_Interface (Object)"
            else:
                obj_in_body = "Object"

            connect_body = """
      Unchecked_Do_Signal_Connect
        (Object      => %s,
         C_Name      => C_Name,
         Marshaller  => %s'Access,
         Handler     => Cb_To_Address (Handler),  --  Set in the closure
         After       => After)""" % (
                obj_in_body,
                marshname,
            )

            marsh_local, marsh_body = self._marshall_gvalue(profile)

            connect = Subprogram(
                name="Connect",
                plist=[
                    Parameter("Object", selftype),
                    Parameter("C_Name", "Glib.Signal_Name"),
                    Parameter("Handler", name),
                    Parameter("After", "Boolean"),
                ],
                code=[connect_body],
            )
            section.add(connect, in_spec=False)

            if isinstance(selftype, Interface):
                addr_to_obj = "%s (Unchecked_To_Interface (Params, 0))" % selftype.ada
            else:
                addr_to_obj = "%s (Unchecked_To_Object (Params, 0))" % selftype.ada

            marsh = Subprogram(
                name=marshname,
                plist=[
                    Parameter("Closure", "GClosure"),
                    Parameter("Return_Value", "Glib.Values.GValue"),
                    Parameter("N_Params", "Glib.Guint"),
                    Parameter("Params", "Glib.Values.C_GValues"),
                    Parameter("Invocation_Hint", "System.Address"),
                    Parameter("User_Data", "System.Address"),
                ],
                local_vars=[
                    Local_Var(
                        "H",
                        "constant %s" % name,
                        "Address_To_Cb (Get_Callback (Closure))",
                    ),
                    Local_Var("Obj", selftype.ada, constant=True, default=addr_to_obj),
                ]
                + marsh_local,
                convention="C",
                code=[marsh_body],
            )
            section.add(marsh, in_spec=False)

        return name, callback, profile

    def _signals(self):
        """Emit Ada bindings for every ``<signal>`` in this class:
        one ``Signal_<Name>`` constant per signal, plus ``On_<Name>``
        connect procedures (one taking a callback, one taking a slot
        object). The marshallers are emitted in the body via
        :meth:`_generate_marshaller` and
        :meth:`_generate_slot_marshaller`.
        """
        signals = list(self.node.findall(gsignal))
        if signals:
            adasignals = []
            section = self.pkg.section("Signals")
            section.sort_objects = False  # preserve insertion order

            # If at least one signal gets a On_* procedure
            for s in signals:
                if self.gtkpkg.get_method(cname="::%s" % s.get("name")).bind():
                    self.pkg.add_with("Gtkada.Bindings", specs=False)
                    self.pkg.add_with("Glib.Values", specs=False)
                    self.pkg.add_with("Gtk.Arguments", specs=False)
                    self.pkg.add_with(
                        "Ada.Unchecked_Conversion", specs=False, do_use=False
                    )
                    break

            signals.sort(key=lambda x: x.get("name"))

            for s in signals:
                gtkmethod = self.gtkpkg.get_method(cname="::%s" % (s.get("name")))
                bind = gtkmethod.bind()

                name = s.get("name")

                if self.is_gobject:
                    selftype = GObject(
                        "%(typename)s" % self._subst, allow_none=True, classwide=True
                    )
                    on_selftype = GObject(
                        "%(typename)s" % self._subst, allow_none=False, classwide=False
                    )
                elif self.is_interface:
                    on_selftype = selftype = Interface("%(typename)s" % self._subst)
                else:
                    on_selftype = selftype = Proxy("%(typename)s" % self._subst)

                # We need to parse the profile twice, so that the with
                # statements are set both in self.pkg and in
                # gtkada.marshallers
                handler_type_name, sub, profile = self._generate_marshaller(
                    section, selftype, node=s, gtkmethod=gtkmethod
                )

                if bind:
                    slot_handler_type_name, obj_sub = self._generate_slot_marshaller(
                        section, selftype, node=s, gtkmethod=gtkmethod
                    )

                section.add(
                    Code(
                        '   Signal_%s : constant Glib.Signal_Name := "%s";'
                        % (naming.case(name, protect=False), name)
                    ),
                    add_newline=False,
                )

                if bind:
                    connect = Subprogram(
                        name="On_%s" % naming.case(name, protect=False),
                        plist=[
                            Parameter(name="Self", type=on_selftype),
                            Parameter(name="Call", type=Proxy(handler_type_name)),
                            Parameter(name="After", type="Boolean", default="False"),
                        ],
                        code=['Connect (Self, "%s" & ASCII.NUL, Call, After);' % name],
                    )
                    section.add(connect, add_newline=False)

                    self.pkg.add_with("Glib.Object")
                    obj_connect = Subprogram(
                        name="On_%s" % naming.case(name, protect=False),
                        plist=[
                            Parameter(name="Self", type=on_selftype),
                            Parameter(name="Call", type=Proxy(slot_handler_type_name)),
                            Parameter(
                                name="Slot",
                                type=GObject(
                                    "Glib.Object.GObject",
                                    allow_none=False,
                                    classwide=True,
                                ),
                            ),
                            Parameter(name="After", type="Boolean", default="False"),
                        ],
                        code=[
                            (
                                'Connect_Slot (Self, "%s" & ASCII.NUL,'
                                + " Call, After, Slot);"
                            )
                            % name
                        ],
                    )
                    section.add(obj_connect)

                doc = "\n\n".join(gtkmethod.get_doc(default=_get_clean_doc(s)))
                if doc:
                    section.add(Code("  %s" "" % doc, iscomment=True))

                if not bind:
                    sub.name = "Handler"
                    section.add("--  Callback for this signal:")
                    section.add(
                        Code(
                            sub.profile(pkg=self.pkg, maxlen=69),
                            fill=False,
                            iscomment=True,
                        )
                    )

                if profile.returns_doc or len(profile.params) > 1:
                    doc = "\n Callback parameters:" + sub.formatted_doc()
                    section.add(Code(doc, fill=False, iscomment=True))

    def _implements(self):
        """For every GIR ``<implements>`` of this class, emit the
        ``Implements_<Interface>`` ``Glib.Types.Implements``
        instantiation together with the ``"+"`` (cast to interface)
        and ``"-"`` (cast back to object) renames, and replicate
        the inherited primitive operations in an
        ``Inherited subprograms`` section.
        """

        implements = list(self.node.findall(nimplements)) or []

        for impl in implements:
            # "name" can be either a short name (e.g. "Buildable") or a
            # qualified name (e.g. "Gtk.Buildable").
            name = impl.get("name")
            impl_ns = self.rootNode.find(namespace).get("name")
            qname = self.gir.resolve_interface_name(name, namespace_name=impl_ns)

            # If the interface is purposefully not bound
            if "--%s" % qname in interfaces:
                continue

            intf = self.gir.interfaces[qname]

            type = naming.type(intf.ctype)
            if "." in type.ada:
                self.pkg.add_with(type.ada[: type.ada.rfind(".")])
                self.pkg.add_with("Glib.Types")

            impl = dict(
                name=qname,
                adatype=base_name(type.ada),
                impl=type.ada,
                interface=intf,
                body="",
                pkg="%(typename)s" % self._subst,
            )
            impl["code"] = (
                """package Implements_%(adatype)s is new Glib.Types.Implements
       (%(impl)s, %(pkg)s_Record, %(pkg)s);
   function "+"
      (Widget : access %(pkg)s_Record'Class)
      return %(impl)s
      renames Implements_%(adatype)s.To_Interface;
   function "-"
      (Interf : %(impl)s)
      return %(pkg)s
      renames Implements_%(adatype)s.To_Object;
"""
                % impl
            )

            self.implements[qname] = impl

        # For an interface, we also define "+" to cast to itself. This is used
        # when writting custom bodies for the methods of the interface, so that
        # those bodies can be reused for the types that implement the
        # interface. See GtkTreeModel.

        if self.is_interface:
            self.implements[""] = {
                "name": self._subst["typename"],
                "interface": None,
                "code": """function "+" (W : %(typename)s) return %(typename)s;
    pragma Inline ("+"); """
                % self._subst,
                "body": """function "+" (W : %(typename)s) return %(typename)s is
begin
   return W;
end "+";"""
                % self._subst,
            }

        if self.implements:

            # Duplicate the subprograms from the interfaces. This doesn't
            # quite work: for instance, Gtk.About_Dialog already has a
            # Get_Name, so we can't redefine the one inherited from Buildable.
            section = self.pkg.section("Inherited subprograms (from interfaces)")

            for impl in sorted(self.implements.keys()):
                impl = self.implements[impl]
                if impl["name"] == "Gtk.Buildable" or impl["name"] == "Buildable":
                    # Do not repeat for buildable, that's rarely used

                    section.add_comment(
                        "Methods inherited from the Buildable interface are"
                        + " not duplicated here since they are meant to be"
                        + " used by tools, mostly. If you need to call them,"
                        + ' use an explicit cast through the "-" operator'
                        + " below."
                    )

                    continue

                interf = impl["interface"]

                # Ignore interfaces that we haven't bound
                if interf is not None and not hasattr(interf, "gtkpkg"):
                    print(
                        f"{self.name}: methods for interface "
                        f"{impl['name']} were not bound"
                    )
                elif interf is not None:
                    all = interf.node.findall(nmethod)
                    for c in all:
                        cname = c.get(cidentifier)
                        gtkmethod = interf.gtkpkg.get_method(cname)
                        interfmethod = self.gtkpkg.get_method(cname)

                        if interfmethod.bind():
                            self._handle_function(
                                section,
                                c,
                                showdoc=False,
                                gtkmethod=gtkmethod,
                                ismethod=True,
                                isinherited=True,
                            )

            section = self.pkg.section("Interfaces")
            section.add_comment(
                "This class implements several interfaces. See Glib.Types"
            )

            for impl in sorted(self.implements.keys()):
                impl = self.implements[impl]
                section.add_comment("")
                section.add_comment('- "%(name)s"' % impl)
                section.add(impl["code"])
                if impl["body"]:
                    section.add(impl["body"], in_spec=False)

    def add_list_binding(self, section: Section, adaname: str, ctype: CType, singleList: bool):
        """Instantiate ``Glib.Glist.Generic_List`` (or its single-linked
        counterpart) for the given element type, along with the
        ``Convert`` helpers needed by the generic. The instance is
        emitted in ``section`` under the name ``adaname``.
        """

        conv = "%s->Address" % ctype.ada
        decl = ""
        body = ""

        if conv not in self.conversions:
            self.conversions[conv] = True

            base = "function Convert (R : %s) return System.Address" % (ctype.ada)

            decl += base + ";\n"
            body += base + " is\nbegin\n"

            if isinstance(ctype, Proxy):
                body += "return Glib.To_Address (Glib.C_Proxy (R));"
            elif isinstance(ctype, Interface):
                # An interface is a derived type of System.Address (see
                # Glib.Types.GType_Interface), so a type conversion is enough.
                body += "return System.Address (R);"
            else:
                body += "return Get_Object (R);"

            body += "\nend Convert;\n\n"

        conv = "Address->%s" % ctype.ada
        if conv not in self.conversions:
            self.conversions[conv] = True

            decl += "function Convert (R : System.Address) return %s;\n" % (ctype.ada)
            body += "function Convert (R : System.Address) return %s is\n" % (ctype.ada)

            if isinstance(ctype, Proxy):
                body += (
                    "begin\nreturn %s " % ctype.ada
                    + "(Glib.C_Proxy'(Glib.To_Proxy (R)));"
                )

            elif isinstance(ctype, Interface):
                body += "begin\nreturn %s (R);" % ctype.ada

            elif isinstance(ctype, Tagged):
                # Not a GObject ?
                body += "begin\nreturn From_Object (R);"

            else:
                # For ada_access_root types, the access type may live in the
                # namespace root package (for example Gdk.Gdk_Device) while
                # the tagged record stays in a child package
                # (Gdk.Device.Gdk_Device_Record).
                record_name = (
                    ctype._record_ada_name()
                    if hasattr(ctype, "_record_ada_name")
                    else "%s_Record" % ctype.ada
                )
                body += "\n".join([
                    "Stub : %s;" % record_name,
                    "begin",
                    "   return %s (Glib.Object.Get_User_Data (R, Stub));" % (ctype.ada)
                ])

            body += "\nend Convert;"

        if singleList:
            pkg = "GSlist"
            generic = "Generic_SList"
        else:
            pkg = "Glist"
            generic = "Generic_List"

        self.pkg.add_with("Glib.%s" % pkg)

        decl += "package %s is new %s (%s);\n" % (adaname, generic, ctype.ada)
        section.add(decl)
        section.add(body, in_spec=False)

    def record_binding(
        self,
        section: Section,
        ctype: str,
        adaname: Optional[str],
        type: CType,
        override_fields: dict[str, CType],
        unions: list[tuple[str, str]],
        private: bool,
    ):
        """Create the binding for a <record> or <union> type.
        override_fields has the same format as returned by
        GtkAdaPackage.records()
        """
        base = adaname or base_name(type.ada)

        try:
            node = gir.records[ctype]
        except KeyError:
            # The package doesn't contain a type (for instance GtkMain)
            return

        gir.bound.add(ctype)

        is_union = node.tag == nunion
        first_field_ctype = None

        fields = []  # array of (name,type,default) tuples

        # Constants for code insertion
        def from_objfree_decl(typename: str) -> str:
            lines = [
                'function From_Object_Free',
                f"   (B : not null access {typename}) return {typename};",
                'pragma Inline (From_Object_Free);',
                '--  Return the underlying object and free the pointer.',
                '--  This is meant to be used internally by GtkAda, ',
                '--  and should not in general be called by user code.'
            ]
            return "\n".join(lines)

        def from_objfree_body(typename: str) -> str:
            lines = [
                '\n----------------------',
                '-- From_Object_Free --',
                '----------------------\n',
                'function From_Object_Free',
                f"   (B : not null access {typename}) return {typename}",
                'is',
                f"   Result : constant {typename} := B.all;",
                'begin',
                "   Glib.g_free (B.all'Address);",
                '   return Result;',
                'end From_Object_Free;'
            ]
            return "\n".join(lines)

        # Check if we have forced the mapping as a C proxy ?

        if naming.type_exceptions.get(ctype, None) is None or not isinstance(
            naming.type_exceptions[ctype], Proxy
        ):

            for field in node.findall(nfield):
                name = field.get("name")

                ftype = None
                type = _get_type(field)
                cb = field.findall(ncallback)

                if type:
                    ftype = override_fields.get(name, None)
                    if ftype is None:
                        if not first_field_ctype and is_union:
                            t = field.findall(ntype)
                            assert t, "No type info for %s.%s" % (ctype, name)

                            ctype = t[0].get(ctype_qname)
                            if not ctype:
                                # <type name="..."> has no c:type attribute,
                                # so we try to map the name to a Girname
                                ctype = naming.girname_to_ctype[t[0].get("name")]

                            first_field_ctype = ctype

                        ftype = type

                elif cb:
                    # ??? JL: Should properly bind the callback here.
                    # For now, we just use a System.Address to maintain the
                    # record integrity
                    ftype = override_fields.get(name, None)
                    if ftype is None:
                        ftype = AdaType("System.Address", pkg=self.pkg)

                else:
                    print(f"WARNING: Field '{name}.{base}' has no type")
                    print(" generated record is most certainly incorrect")

                if ftype is not None:
                    add_with = not isinstance(ftype, RecordFieldCustomType)
                    if ftype.ada in ("GSList", "GList") and private:
                        ftype = "System.Address"
                        default_value = "System.Null_Address"
                    else:
                        default_value = ftype.default_record_field_value
                        ftype = ftype.record_field_type(pkg=self.pkg)

                    if add_with:
                        self.pkg.add_with(package_name(ftype))
                    fields.append((naming.case(name), ftype, default_value))

        assert self.pkg is not None
        # Insert From_Object_Free into GtkAda section
        objfree_section = self.pkg.section("GtkAda additions")
        if not fields:
            section.add(f"\ntype {base} is new Glib.C_Proxy;")
            objfree_section.add(from_objfree_decl(base))
            objfree_section.add(from_objfree_body(base), in_spec=False)

        else:
            if private:
                section.add(f"\ntype {base} is private;")
                objfree_section.add(from_objfree_decl(base))
                adder = self.pkg.add_private
            else:
                adder = section.add

            if is_union:
                enums = self.get_enumeration_values(first_field_ctype)
                enums_dict = {ctype: adatype for ctype, adatype in enums}
                text = (
                    "\ntype %s (%s : %s := %s) is record\n"
                    % (base, fields[0][0], fields[0][1], enums[0][1])
                    + "    case %s is\n" % fields[0][0]
                )
                for index, f in enumerate(fields):
                    if index != 0:
                        when_stmt = []
                        if unions:
                            for v, key in unions:
                                # applies to field
                                if key.lower() == f[0].lower():
                                    when_stmt.append(enums_dict[v])
                        else:
                            when_stmt = [enums[index][1]]

                        if not when_stmt:
                            print(f"ERROR: no discriminant value for field {f[0]}")

                        text += "\n      when %s =>\n %s : %s;\n" % (
                            "\n          | ".join(when_stmt),
                            f[0],
                            f[1],
                        )

                text += "   end case;\nend record;\n"
                text += "pragma Convention (C, %s);\n" % base
                text += "pragma Unchecked_Union(%s);\n" % base
                adder("\n" + Code(text).format())

            else:
                c = []
                for f in fields:
                    if f[2]:
                        c.append("%s : %s := %s;" % (f[0], f[1], f[2]))
                    else:
                        c.append("%s : %s;" % (f[0], f[1]))

                c = Code(
                    "\ntype %s is record\n" % base
                    + "\n".join(c)
                    + "\nend record;\npragma Convention (C, %s);\n" % base
                )
                adder(c.format("   "))

            if not private:
                objfree_section.add(from_objfree_decl(base))
            objfree_section.add(from_objfree_body(base), in_spec=False)

        section.add(Code(_get_clean_doc(node), iscomment=True))

    def get_enumeration_values(self, enum_ctype: str) -> list[tuple[str, str]]:
        """Return the list of enumeration values for the given enum, as a list
        of tuples  (C identifier, ada identifier)"""

        node = gir.enums[enum_ctype]
        return [
            (m.get(cidentifier), naming.adamethod_name(m.get(cidentifier)))
            for m in node.findall(nmember)
        ]

    def constants_binding(self, section: Section, regexp: str, prefix: str):
        """Emit Ada string-constant declarations for every namespace
        ``<constant>`` whose C name matches ``regexp``. ``prefix``
        is stripped from the C name to compute the Ada identifier.
        Constants annotated as deprecated produce an extra
        ``pragma Obsolescent``.
        """
        constants = []
        r = re.compile(regexp)

        for name, node in gir.constants.items():
            if r.match(name):
                name = name.replace(prefix, "").title()

                gir.bound.add(node.get(ctype_qname))

                type = node.findall(ntype)
                ctype = type[0].get(ctype_qname)
                ftype = naming.type(name="", cname=ctype)
                deprecated = node.get("deprecated")
                deprecated_version = node.get("deprecated-version")

                constval = node.get("value")
                if ftype.ada.endswith('String'):
                    constval = '"' + constval + '"'
                constant_str = '%s : constant %s := %s;' % (
                    name,
                    ftype.ada,
                    constval,
                )

                if deprecated:
                    if deprecated_version:
                        constant_str += (
                            '\npragma Obsolescent (%s, Message => "Deprecated since %s");\n'
                            % (name, node.get("deprecated-version"))
                        )
                    else:
                        constant_str += "\npragma Obsolescent (%s);\n" % (name)

                constants.append(constant_str)

        constants.sort()
        section.add("\n".join(constants))

    def enumeration_binding(
        self,
        section: Section,
        ctype: str,
        type: CType,
        prefix: str,
        asbitfield: bool = False,
        ignore: str = "",
    ):
        """Add to the section the Ada type definition for the <enumeration>
        ctype. type is the corresponding instance of CType().
        This function also handles <bitfield> types.

        :param prefix: is removed from the values to get the default Ada name,
           which can be overridden in data.cname_to_adaname.
        :param ignore: space-separated list of values that should not be
           bound.
        """
        base = base_name(type.ada)
        node = gir.enums[ctype]

        current = 0
        is_default_representation = True

        gir.bound.add(ctype)

        members = []
        ignore = set(ignore.split())

        for member in node.findall(nmember):
            cname = member.get(cidentifier)

            if cname in ignore:
                continue

            m = naming.adamethod_name(cname, warning_if_not_found=False)
            if m is None:
                continue

            if cname == m:
                # No special case ? Attempt a simple rule (remove leading
                # Gtk prefix, and capitalize the value)
                m = cname.replace(prefix, "").title()

            else:
                m = base_name(m)

            # For proper substitution in docs
            naming.add_cmethod(cname=cname, adaname="%s.%s" % (self.name, m))

            value = int(member.get("value"))
            if value != current:
                is_default_representation = False
            current += 1

            members.append((m, value))

        decl = ""

        if node.tag == nenumeration and not asbitfield:
            section.add(
                "type %s is " % base
                + "(\n"
                + ",\n".join(m[0] for m in sorted(members, key=lambda m: m[1]))
                + ");\n"
                + "pragma Convention (C, %s);\n" % base
            )
            section.add(Code(_get_clean_doc(node), iscomment=True))

            if not is_default_representation:
                repr = (
                    "   for %s use (\n" % base
                    + ",\n".join(
                        "      %s => %s" % m
                        for m in sorted(members, key=lambda m: m[1])
                    )
                    + ");\n"
                )
                section.add(repr)

        elif node.tag == nbitfield or asbitfield:
            section.add(
                "\ntype %s is " % base
                + "mod 2 ** Integer'Size;\n"
                + "pragma Convention (C, %s);\n" % base
            )
            section.add(Code(_get_clean_doc(node), iscomment=True))

            for m, value in members:
                decl += "%s : constant %s := %s;\n" % (m, base, value)
            section.add(decl)

        # Special handling for error enum domains
        quarkname: str = node.get(glib_error_domain, '')
        # Generate string and error quark from "glib:error-domain" field
        if base.endswith('_Error') and quarkname.endswith('-error-quark'):
            err_string = base + '_Name'
            err_domain = base + '_Domain'
            quarkdecl = "\n".join([
                f'{err_string}   : constant UTF8_String := "{quarkname}";',
                f"{err_domain} : constant GQuark := Quark_From_String ({err_string});",
                "--  Used to identify error domain in a GError"
            ])
            # GError codes use C representation values, which can differ
            # from Ada enum positions (for example GRegexError's 101).
            # Use a case expression for nondefault representations rather
            # than Enum_Rep, which is not available in standard Ada 2012.
            if is_default_representation:
                error_code = f"Glib.Gint ({base}'Pos (Code))"
            else:
                error_code = (
                    "(case Code is\n"
                    + ",\n".join(
                        f"when {name} => {value}"
                        for name, value in sorted(members, key=lambda m: m[1])
                    )
                    + ")"
                )
            err_match = [
                f'function {base}_Matches',
                f'   (Error : GError; Code : {base}) return Boolean',
                f"is (Error_Matches",
                "       (Error,",
                f"       {err_domain},",
                f"       {error_code}));",
            ]
            section.add(quarkdecl)
            section.add("\n".join(err_match))
            section.add(Code("Convenience helper to match error codes", iscomment=True))

        # A bitfield binds to a G_TYPE_FLAGS descendant, which GObject
        # represents as a guint rather than as a gulong: it needs the flags
        # flavour of the property helpers.
        generic = (
            "Generic_Internal_Flags_Property"
            if node.tag == nbitfield or asbitfield
            else "Generic_Internal_Discrete_Property"
        )

        section.pkg.section("Enumeration Properties").add(
            "package %s_Properties is\n" % base
            + "   new %s (%s);\n" % (generic, base)
            + "type Property_%s is new %s_Properties.Property;\n\n" % (base, base)
        )

        self.pkg.add_with("Glib.Generic_Properties")

    def generate(self, gir: GIR):
        """Build the Ada package for this class.

        This is the main driver of :class:`GIRClass`. It resolves the
        parent type, picks the right type declaration depending on the
        shape (interface / GObject / boxed / proxy / record / subtype)
        and then delegates the per-feature work to the ``_constructors``,
        ``_method_get_type``, ``_methods``, ``_functions``,
        ``_globals``, ``_fields``, ``_virtual_methods``,
        ``_implements``, ``_properties`` and ``_signals`` helpers, in
        that order. Idempotent: a second call is a no-op.
        """
        if self._generated:
            return

        extra_type_processed = []
        extra = self.gtkpkg.extra()
        if extra:
            self.node.extend(extra)

        # The parent is unfortunately specified as a GIR name. But that creates
        # ambiguities when loading both Gtk and Gdk, which for instance both
        # define "Window". So we first look in the same file as the current
        # Class.

        parent_name = self.gtkpkg.parent_type() or self.node.get("parent")
        parent = None
        parent_ctype = None
        if parent_name:
            parent_ctype = naming.girname_to_ctype.get(parent_name)

            if parent_ctype is None and "." in parent_name:
                try:
                    parent = gir.klass(
                        parent_name, namespace_name=self.namespace_name
                    ).node
                except KeyError:
                    parent = gir._get_class_node(self.rootNode, girname=parent_name)
            else:
                parent = gir._get_class_node(self.rootNode, girname=parent_name)

            if parent_ctype is None and parent is not None:
                parent_ctype = parent.get(ctype_qname)
        parent = naming.type(
            name=parent_name,  # GIRName
            cname=parent_ctype,
        ).ada

        if parent and parent.rfind(".") != -1:
            self._subst["parent_pkg"] = package_name(parent)
            self._subst["parent"] = base_name(parent)
        else:
            self._subst["parent_pkg"] = None
            self._subst["parent"] = parent

        self._generated = True

        girdoc = _get_clean_doc(self.node)

        into = self.gtkpkg.into()
        if into:
            # Make sure we have already generated the other package, so that
            # its types go first.
            try:
                klass = gir.klass(into, namespace_name=self.namespace_name)
            except KeyError:
                klass = gir.ctype_interfaces.get(into, None)
                if klass is None:
                    klass = gir.interface(into, namespace_name=self.namespace_name)
            klass.generate(gir)
            into = klass.name  # from now on, we want the Ada name

            # Do not integrate the documentation from the other package, it
            # is likely useless anyway

            girdoc = ""

            # Override the type exception. For instance, from now on we
            # want to use "Gtk.Box.Gtk_HBox" rather than "Gtk.HBox.Gtk_HBox"
            # which doesn't exist
            typename = "%s.%s" % (into, self._subst["typename"])

            # retrieve the old type
            oldtype = naming.type(cname=self.ctype)
            newtype = None
            # and create the new one accordingly
            if isinstance(oldtype, Fundamental):
                newtype = Fundamental(typename)
            if isinstance(oldtype, Tagged):
                newtype = Tagged(typename)
            elif isinstance(oldtype, GObject):
                newtype = GObject(typename)
            elif isinstance(oldtype, Proxy):
                newtype = Proxy(typename)
            elif isinstance(oldtype, Record):
                newtype = Record(typename)
            else:
                raise Exception("Can't override %s for a package with 'into'" % oldtype)
            naming.add_type_exception(override=True, cname=self.ctype, type=newtype)

        gir_namespace = ""
        namespace_node = self.rootNode.find(namespace)
        if namespace_node is not None:
            gir_namespace = namespace_node.get("name", "")

        original_name = self.node.get("name") or ""
        if gir_namespace and original_name:
            original_name = "%s.%s" % (gir_namespace, original_name)

        self.pkg = gir.get_package(
            into or self.ada_package_name,
            ctype=self.ctype,
            doc=girdoc,
            original_name=original_name,
        )

        if self.gtkpkg.ada_elaborate_body():
            self.pkg.elaborate_body = True

        if self._subst["parent_pkg"]:
            self.pkg.add_with("%(parent_pkg)s" % self._subst)

        self.gtktype = self.gtkpkg.get_type(self._subst["typename"])

        section = self.pkg.section("")

        self._declare_type(section)

        for ctype, enum, prefix, asbitfield, ignore in self.gtkpkg.enumerations():

            self.enumeration_binding(
                section, ctype, enum, prefix, asbitfield=asbitfield, ignore=ignore
            )

        for regexp, prefix in self.gtkpkg.constants():
            self.constants_binding(section, regexp, prefix)

        for ctype, enum, adaname, fields, unions, private in self.gtkpkg.records():

            if extra:
                for p in extra:
                    if p.tag == "spec" and p.get("before", None) is not None:
                        n = p.get("before", "")
                        if n == ctype or n == adaname:
                            section.add(p.text, format=p.get("format", "true"))

            self.record_binding(section, ctype, adaname, enum, fields, unions, private)
            if extra:
                for p in extra:
                    if p.tag == "type":
                        n = p.get("link", "")
                        if n == ctype or n == adaname:
                            naming.add_type_exception(
                                cname=p.get("ctype"),
                                type=Proxy(p.get("ada"), p.get("properties", None)),
                                override=p.get("override", "false") == "true",
                            )
                            section.add(p.text)
                            extra_type_processed.append(p.get("ctype"))

        for ada, ctype, single, sect_name in self.gtkpkg.lists():
            sect = self.pkg.section(sect_name)
            self.add_list_binding(sect, ada, ctype, single)

        if extra:
            for p in extra:
                if p.tag == "with_spec":
                    self.pkg.add_with(
                        pkg=p.get("pkg", "Missing package name in <extra>"),
                        do_use=p.get("use", "true").lower() == "true",
                        limited=p.get("limited", "false").lower() == "true",
                    )
                elif p.tag == "with_body":
                    self.pkg.add_with(
                        p.get("pkg"),
                        specs=False,
                        do_use=p.get("use", "true").lower() == "true",
                    )
                elif p.tag == "type" and p.get("ctype") not in extra_type_processed:
                    naming.add_type_exception(
                        cname=p.get("ctype"),
                        type=Proxy(p.get("ada"), p.get("properties", None)),
                        override=p.get("override", "false") == "true",
                    )
                    section.add(p.text)
                elif p.tag == "body":
                    if p.get("before", "true").lower() == "true":
                        # Go before the body of generated subprograms, so that
                        # we can add type definition
                        section.add(p.text, in_spec=False, format=p.get("format", "true"))

        self._constructors()
        self._method_get_type()
        self._methods()

        if self.is_fundamental:
            self.fundamental_adjust_body()
            self.fundamental_finalize_body()

        elif self.is_parent_fundamental:
            self.register_fundamental_constructor()

        if extra:
            s = None
            for p in extra:
                if p.tag == "spec":
                    if p.get("private", "False").lower() == "true":
                        self.pkg.add_private(p.text, at_end=True)
                    else:
                        if p.get("before", None) is None:
                            s = s or self.pkg.section("GtkAda additions")
                            s.add(p.text, format=p.get("format", "true"))
                elif p.tag == "body" and p.get("before", "true").lower() != "true":
                    s.add(p.text, in_spec=False, format=p.get("format", "true"))

        self._functions()
        self._globals()
        self._fields()

        self._virtual_methods()

        if not into and self.name != "Gtk.Widget":
            self._implements()
        self._properties()
        self._signals()

    def _declare_type(self, section: Section):
        """Emit the obsolescence pragma (if any) and the core Ada type
        declaration for this class, picking the right shape (interface /
        subtype / gdk-event subclass / proxy / boxed / fundamental /
        record) based on the flags set in ``__init__``. Called once from
        :meth:`generate`.
        """

        if self.gtkpkg.is_obsolete():
            pragma_lines = ["pragma Obsolescent;"]
            doc_deprecated = self.gtkpkg.get_doc_deprecated()
            if doc_deprecated:
                # Clean up the text: strip whitespace and replace newlines with spaces
                doc_text = doc_deprecated.strip()
                doc_text = " ".join(doc_text.split())
                # Keep the indented comment within the Ada line limit.
                pragma_lines.extend("--  " + line for line in textwrap.wrap(doc_text, width=72))
            # Combine all lines and add as a single section to avoid blank lines
            section.add("\n".join(pragma_lines))

        if not self.has_toplevel_type:
            pass

        elif self.is_interface:
            self.pkg.add_with("Glib.Types")
            subst = dict(self._subst, null_name=naming.type_exceptions[self.ctype].null_name())
            section.add(
                """type %(typename)s is new Glib.Types.GType_Interface;
%(null_name)s : constant %(typename)s;"""
                % subst
            )

            self.pkg.add_private(
                """
   %(null_name)s : constant %(typename)s :=
      %(typename)s (Glib.Types.Null_Interface);"""
                % subst
            )

        elif self.gtktype.is_subtype():
            section.add(
                """
subtype %(typename)s_Record is %(parent)s_Record;
subtype %(typename)s is %(parent)s;"""
                % self._subst
            )

        elif self.is_gdk_event_subclass:
            section.add(
                """
type %(typename)s is new %(parent)s with null record;"""
                % self._subst
            )

        elif self.is_proxy:
            section.add(
                """
   type %(typename)s is new Glib.C_Proxy;"""
                % self._subst
            )

        elif self.is_boxed:
            # The type is not private so that we can directly instantiate
            # generic packages for lists of this type.

            subst = dict(self._subst, null_name=naming.type_exceptions[self.ctype].null_name())

            section.add(
                """
   type %(typename)s is new Glib.C_Boxed with null record;
   %(null_name)s : constant %(typename)s;

   function From_Object (Object : System.Address) return %(typename)s;
   function From_Object_Free (B : access %(typename)s'Class) return %(typename)s;
   pragma Inline (From_Object_Free, From_Object);
"""
                % subst
            )

            # Insert constant declaration at the end of the package, to avoid
            # freezing issues
            self.pkg.add_private(
                (
                    "   %(null_name)s : constant %(typename)s :=\n"
                    "      (Glib.C_Boxed with null record);\n"
                )
                % subst,
                at_end=True,
            )

            section.add(
                """
   function From_Object_Free
      (B : access %(typename)s'Class) return %(typename)s
   is
      Result : constant %(typename)s := %(typename)s (B.all);
   begin
      Glib.g_free (B.all'Address);
      return Result;
   end From_Object_Free;

   function From_Object (Object : System.Address) return %(typename)s is
      S : %(typename)s;
   begin
      S.Set_Object (Object);
      return S;
   end From_Object;
"""
                % self._subst,
                in_spec=False,
            )

        elif self.is_fundamental:
            self.fundamental_spec(section)

        elif self._subst["parent"] is None:
            # Likely a public record type (ie with visible fields).
            # Automatically add it to the list of records to bind.

            self.gtkpkg.add_record_type(self.ctype)

        else:
            if self.gtkpkg.ada_access_root() and "." in self.name:
                namespace_pkg = self.name.split(".", 1)[0]
                section.add(
                    """
type %(typename)s_Record is new %(parent)s_Record with null record;
subtype %(typename)s is %(namespace_pkg)s.%(typename)s;"""
                    % {**self._subst, "namespace_pkg": namespace_pkg}
                )
            else:
                section.add(
                    """
type %(typename)s_Record is new %(parent)s_Record with null record;
type %(typename)s is access all %(typename)s_Record'Class;"""
                    % self._subst
                )

    def fundamental_spec(self, section: Section):
        """Build the specification for fundamental class.

        Implementation based on Ada.Finalization.Controlled class
          and implement Adjust/Finalize if ref/unref defined
        """

        self.pkg.add_with("Ada.Finalization")

        # force `with System; use System;`
        self.pkg.spec_withs["System"] = (True, False, False)

        t = self._subst["typename"] + "_Record"
        self.has_ref = self.node.get(glib_ref_func) is not None
        self.has_unref = self.node.get(glib_unref_func) is not None

        section.add(
                """
   type %(typename)s_Record is abstract new Ada.Finalization.Controlled with private;
   type %(typename)s is access all %(typename)s_Record'Class;
""" % self._subst
        )

        # additions
        section = self.pkg.section("GtkAda additions")

        subp = Subprogram(
            name="Is_Created",
            plist=[Parameter(name="Self", type=t, mode="not null access", classwide=True)],
            returns=AdaType("Boolean"),
            code=["""
      return Self.Ptr /= System.Null_Address"""],
            showdoc=True,
            doc="Retrn True if Self is initialized with Gtk object"
        )
        section.add(subp)

        subp = Subprogram(
            name="Get_Object",
            plist=[Parameter(name="Self", type=t, mode="access", classwide=True)],
            returns=AdaType("System.Address"),
            code=["""
      if Self = null then
         return System.Null_Address;
      else
         return Self.Ptr;
      end if"""],
            showdoc=True,
            doc="For internal usage. Do not call manualy."
        )
        section.add(subp)

        subp = Subprogram(
            name="Set_Object",
            plist=[Parameter(name="Self", type=t, mode="not null access", classwide=True),
                   Parameter(name="Object", type="System.Address", mode="in")],
            code=["""
      Self.Ptr := Object"""],
            showdoc=True,
            doc="For internal usage. Do not call manualy."
        )
        section.add(subp)

        self.pkg.add_with("Ada.Tags.Generic_Dispatching_Constructor", specs=False, do_use=False)

        section.add(
            ("function Dispatching_Constructor is\n"
             + " new Ada.Tags.Generic_Dispatching_Constructor\n"
             + "  (%s, System.Address, Create);"
            ) % t,
            in_spec=False,
        )

        subp = Subprogram(
            name="From_Object_Full_Ownership",
            plist=[Parameter(name="Object", type="System.Address")],
            returns=AdaType("%(typename)s" % self._subst),
            local_vars=[
                Local_Var(
                    "T",
                    "Glib.GType",
                ),
                Local_Var(
                    "O",
                    "aliased System.Address",
                    "System.Null_Address",
                ),
                Local_Var(
                    "Result",
                    "%(typename)s" % self._subst,
                )
            ],
            code=["""
        if Object /= System.Null_Address then
            T := Glib.Instance_Get_Type (Object);
            Result := new %(typename)s_Record'Class'
              (Dispatching_Constructor
                (Ada.Tags.Internal_Tag (Glib.Type_Name (T)), O'Access));
            Set_Object (Result, Object);
            return Result;
        else
            return null;
        end if;
        exception
           when Ada.Tags.Tag_Error =>
              Result := new Dummy_%(typename)s_Record'(Create (O'Access));
              Set_Object (Result, Object);
              return Result""" % self._subst],
            showdoc=True,
            doc="For internal usage. Do not call manualy."
        )
        section.add(subp)

        subp = Subprogram(
            name="From_Object_None_Ownership",
            plist=[Parameter(name="Object", type="System.Address")],
            returns=AdaType("%(typename)s" % self._subst),
            local_vars=[
                Local_Var(
                    "Result",
                    "%(typename)s" % self._subst,
                )
            ],
            code=["""
        Result := From_Object_Full_Ownership (Object);
        if Result /= null then
           --  To call Ref
           Adjust (Result.all);
        end if;
        return Result""" % self._subst],
            showdoc=True,
            doc="For internal usage. Do not call manualy."
        )
        section.add(subp)

        section.add(
            ("function Create (Ptr: not null access System.Address) return %s is abstract;"
            ) % t,
            in_spec=True,
        )
        section.add(
            ("type Dummy_%(typename)s_Record is new %(typename)s_Record with private;\n"
             + "function Create (Ptr: not null access System.Address) return Dummy_%(typename)s_Record;"
            ) % self._subst,
            in_spec=True,
        )

        subp = Subprogram(
            name="Create",
            plist=[Parameter(name="Ptr", type="not null access System.Address")],
            returns=AdaType("Dummy_%s" % t),
            local_vars=[
                Local_Var(
                    "Result",
                    "Dummy_%s" % t,
                )
            ],
            code=["""
        return Result"""],
            showdoc=False,
            no_spec=True,
        )
        section.add(subp)

        # private part
        self.pkg.add_private(
                """
   type Dummy_%(typename)s_Record is new %(typename)s_Record with null record;
""" % self._subst
        )

        if self.has_unref:
            self.pkg.add_private(
                """   overriding procedure Finalize (Object : in out %s);""" % t
        )

        if self.has_ref:
            self.pkg.add_private(
                """   overriding procedure Adjust (Object : in out %s);""" % t
        )

        self.pkg.add_private(
                """
   type %s is abstract new Ada.Finalization.Controlled with record
      Ptr : System.Address := System.Null_Address;
   end record;
""" % t
        )

        # withes all nested classes to call Register_Tag and register constructors
        for c in self.gir.classes.values():
            if (
                c.is_parent_fundamental
                and not c.is_fundamental
                and self._subst["typename"] == c.get_fundamental_name()
            ):
                self.pkg.add_with(c.name, specs=False, do_use=False, might_be_unused=True)

    def fundamental_adjust_body(self):
        """Generate body for Adjust for fundamental type"""

        if not self.has_ref:
            return

        t = self._subst["typename"] + "_Record"
        section = self.pkg.section("Methods")
        subp = Subprogram(
            name="Adjust",
            plist=[Parameter(name="Object", type=t, mode="in out")],
            code=["""
      if Object.Ptr /= System.Null_Address then
         Object.Ptr := Ref (Object.Ptr);
      end if"""],
            showdoc=False,
            no_spec=True,
            overriding=True,
        )
        subp.add_nested(self.internal_c_ref_unref_subp(self.node.get(glib_ref_func), "Ref"))
        section.add(subp)

    def fundamental_finalize_body(self):
        """Generate body for Finalize for fundamental type"""

        if not self.has_unref:
            return

        t = self._subst["typename"] + "_Record"
        section = self.pkg.section("Methods")
        subp = Subprogram(
            name="Finalize",
            plist=[Parameter(name="Object", type=t, mode="in out")],
            code=["""
        if Object.Ptr /= System.Null_Address then
            Unref (Object.Ptr);
            Object.Ptr := System.Null_Address;
        end if"""],
            showdoc=False,
            no_spec=True,
            overriding=True,
        )
        subp.add_nested(self.internal_c_ref_unref_subp(self.node.get(glib_unref_func), "Unref"))
        section.add(subp)

    def internal_c_ref_unref_subp(self, name: str, adaname: str) -> Optional[Subprogram]:
        """Generate binding for c ref/unref method"""

        local_vars = []
        internal_call = []

        for c in self.node.findall(nmethod):
            cname = c.get(cidentifier)
            if cname == name:
                gtkmethod = self.gtkpkg.get_method(cname=cname)
                profile = SubprogramProfile.parse(node=c, gtkmethod=gtkmethod, pkg=self.pkg)
                profile.add_self_param(
                    self.pkg, self._subst["cname"], inherited=False
                )
                c_params = profile.c_params(local_vars, internal_call)
                return Subprogram(
                    name=adaname,
                    returns=profile.returns,
                    lang="ada->c",
                    plist=c_params,
                ).import_c(cname)

    def register_fundamental_constructor(self):
        """Generate constructor to create class based on fundamental class."""

        section = self.pkg.section("GtkAda additions")
        subp = Subprogram(
            name="Create",
            plist=[Parameter(name="Object", type="not null access System.Address")],
            returns=AdaType("%(typename)s_Record" % self._subst),
            local_vars=[
                Local_Var(
                    "Result",
                    "%(typename)s_Record" % self._subst,
                )
            ],
            code=["""
        return Result"""],
            showdoc=False,
            no_spec=False,
            overriding=True,
        )
        section.add(subp)

        self.pkg.add_private(
            """   for %(typename)s_Record'External_Tag use "%(cname)s";""" % self._subst
        )

    def get_fundamental_name(self) -> Optional[str]:
        """Return the name of base fundamental class

        """
        name = None
        p = self.node.get("parent", None)
        while p is not None:
            c = self.gir.klass("Gtk" + p, raise_error=False)

            if c is None:
                c = self.gir.klass("Gsk" + p, raise_error=False)

            if c is None:
                break
            elif c.is_fundamental:
                name = c._subst["typename"]
                break
        return name

# Module-level handles to the parsed GIR data and the TOML override
# registry. They are assigned by :func:`main` and read from class
# methods that need them (e.g. :meth:`GIRClass.record_binding`,
# :meth:`GIRClass.enumeration_binding`, :meth:`GIRClass._implements`).
gir = None
gtkada = None


_ADA_COPYRIGHT_HEADER = """\
------------------------------------------------------------------------------
--                                                                          --
--      Copyright (C) 1998-2000 E. Briot, J. Brobecker and A. Charlet       --
--                     Copyright (C) 2000-2026, AdaCore                     --
--                                                                          --
-- This library is free software;  you can redistribute it and/or modify it --
-- under terms of the  GNU General Public License  as published by the Free --
-- Software  Foundation;  either version 3,  or (at your  option) any later --
-- version. This library is distributed in the hope that it will be useful, --
-- but WITHOUT ANY WARRANTY;  without even the implied warranty of MERCHAN- --
-- TABILITY or FITNESS FOR A PARTICULAR PURPOSE.                            --
--                                                                          --
-- As a special exception under Section 7 of GPL version 3, you are granted --
-- additional permissions described in the GCC Runtime Library Exception,   --
-- version 3.1, as published by the Free Software Foundation.               --
--                                                                          --
-- You should have received a copy of the GNU General Public License and    --
-- a copy of the GCC Runtime Library Exception along with this program;     --
-- see the files COPYING3 and COPYING.RUNTIME respectively.  If not, see    --
-- <http://www.gnu.org/licenses/>.                                          --
--                                                                          --
------------------------------------------------------------------------------
"""

_C_COPYRIGHT_HEADER = """\
/*****************************************************************************
 *               GtkAda - Ada95 binding for Gtk+/Gnome                       *
 *                                                                           *
 *   Copyright (C) 1998-2000 E. Briot, J. Brobecker and A. Charlet           *
 *                     Copyright (C) 2000-2026, AdaCore                      *
 *                                                                           *
 * This library is free software;  you can redistribute it and/or modify it  *
 * under terms of the  GNU General Public License  as published by the Free  *
 * Software  Foundation;  either version 3,  or (at your  option) any later  *
 * version. This library is distributed in the hope that it will be useful,  *
 * but WITHOUT ANY WARRANTY;  without even the implied warranty of MERCHAN-  *
 * TABILITY or FITNESS FOR A PARTICULAR PURPOSE.                             *
 *                                                                           *
 * As a special exception under Section 7 of GPL version 3, you are granted  *
 * additional permissions described in the GCC Runtime Library Exception,    *
 * version 3.1, as published by the Free Software Foundation.                *
 *                                                                           *
 * You should have received a copy of the GNU General Public License and     *
 * a copy of the GCC Runtime Library Exception along with this program;      *
 * see the files COPYING3 and COPYING.RUNTIME respectively.  If not, see     *
 * <http://www.gnu.org/licenses/>.                                           *
 *
 *****************************************************************************

This file is automatically generated from the .gir files
*/
#include <gtk/gtk.h>
"""


def _strip_skip_prefix(name: str) -> str:
    """Remove all leading dashes from beginning of string"""
    return name.lstrip('-')


def _parse_command_line():
    """Parse argv and return the validated options namespace."""
    parser = OptionParser()
    parser.add_option(
        "--gir-file",
        help="input GTK .gir file",
        action="append",
        dest="gir_file",
        metavar="FILE",
    )
    parser.add_option(
        "--toml-dir",
        help="input location of GtkAda package toml files",
        dest="toml_dir",
        metavar="FILE",
    )
    parser.add_option(
        "--ada-output",
        help="Ada language output file",
        dest="ada_outfile",
        metavar="FILE",
    )
    parser.add_option(
        "--c-output", help="C language output file", dest="c_outfile", metavar="FILE"
    )
    (options, _args) = parser.parse_args()

    missing_files = []
    if options.gir_file is None:
        missing_files.append("GIR file")
    if options.toml_dir is None:
        missing_files.append("binding toml directory")
    if options.ada_outfile is None:
        missing_files.append("Ada output file")
    if options.c_outfile is None:
        missing_files.append("C output file")
    if missing_files:
        parser.error("Must specify files:\n\t" + ", ".join(missing_files))

    return options


def _set_copyright_headers():
    """Install the Ada and C copyright headers into the output classes
    so that every generated Ada package and the C glue file get them.
    """
    Package.copyright_header = _ADA_COPYRIGHT_HEADER
    gir.ccode = _C_COPYRIGHT_HEADER


def _emit_enums():
    """Emit the standalone enumeration packages listed in
    :data:`data.enums`. Each entry becomes a "fake" GIRClass with no
    toplevel type, so that the enum declarations end up in a dedicated
    package such as ``Gtk.Enums``.
    """
    for the_ctype in enums:
        node = Element(nclass, {ctype_qname: the_ctype})
        root = Element(nclass)

        cl = gir._create_class(
            rootNode=root,
            node=node,
            identifier_prefix="",
            is_interface=False,
            is_gobject=False,
            has_toplevel_type=False,
        )
        cl.generate(gir)


def _emit_interfaces():
    """Emit one package per interface listed in :data:`data.interfaces`.
    Names prefixed with ``--`` are not bound but still marked as
    "covered" so they do not show up in the unbound report.
    """
    for name in interfaces:
        if name.startswith("--"):
            skipped = name[2:]
            try:
                skipped = gir.resolve_interface_name(skipped)
            except KeyError:
                # Keep unknown names as-is so the unbound report behavior
                # stays stable when a skipped interface is not in the GIR set.
                pass
            gir.bound.add(skipped)
            continue

        qname = gir.resolve_interface_name(name)
        gir.interfaces[qname].generate(gir)
        gir.bound.add(qname)


def _emit_widgets():
    """Emit one package per widget/record listed in :data:`data.binding`.
    Manual/non-class entries listed in :data:`data.manual_binding` are
    emitted through TOML glue lookups. Names
    prefixed with ``--`` are skipped (but marked as covered).
    Bindings missing from the GIR data (e.g. pure-toml glue packages
    like ``GIO``) are fabricated on the fly from a stub XML node.
    """

    def _normalize_ctype(name: Optional[str]) -> Optional[str]:
        if not name:
            return name
        return name.rstrip("*")

    def _manual_ctype(name: str) -> Optional[str]:
        """Resolve a manual entry name to the TOML package key/ctype."""
        if "." in name:
            try:
                qname = gir.resolve_interface_name(name)
                return _normalize_ctype(gir.interfaces[qname].ctype)
            except KeyError:
                mapped = naming.girname_to_ctype.get(name)
                if mapped:
                    return _normalize_ctype(mapped)
                return _normalize_ctype(naming.ctype_from_girname(name))

        return _normalize_ctype(name)

    root = Element(nclass)

    # `binding` now contains GIR class/record/union names only.
    for entry in binding:
        skipped = entry.startswith("--")
        lookup_name = _strip_skip_prefix(entry)

        if skipped:
            try:
                the_ctype = gir.resolve_class_name(lookup_name)
            except KeyError:
                the_ctype = lookup_name
            gir.bound.add(the_ctype)
            continue

        the_ctype = gir.resolve_class_name(lookup_name)

        e: GIRClass = gir.classes[the_ctype]
        e.generate(gir)
        gir.bound.add(the_ctype)

    for entry in manual_binding:
        skipped = entry.startswith("--")
        lookup_name = _strip_skip_prefix(entry)
        the_ctype = _manual_ctype(lookup_name)

        if skipped:
            gir.bound.add(the_ctype)
            continue

        e = gir.classes.get(the_ctype)
        if e is not None:
            e.generate(gir)
            gir.bound.add(the_ctype)
            continue

        cl = gtkada.get_pkg(the_ctype)
        if not cl:
            cl = gtkada.get_pkg(lookup_name)

        if not cl:
            raise KeyError(
                "Unknown manual binding '%s' (resolved as '%s')" %
                (lookup_name, the_ctype)
            )

        node = Element(nclass, {ctype_qname: the_ctype})
        e = gir.classes[the_ctype] = gir._create_class(
            rootNode=root, node=node, is_interface=False, identifier_prefix=""
        )

        e.generate(gir)
        gir.bound.add(the_ctype)


def _emit_gdk_event_subclasses():
    """Emit one package per GdkEvent subclass discovered in GIR.

    We keep ``GdkEvent`` itself under manual control, but automatically
    generate every ``Gdk*Event`` class whose GIR parent is ``Event``.
    This yields dedicated Ada packages for each event subclass, each one
    containing only the methods declared in that GIR subclass.
    """

    explicitly_skipped = {_strip_skip_prefix(x) for x in binding if x.startswith("--")}

    for ctype, klass in sorted(gir.classes.items()):
        if ctype in explicitly_skipped:
            continue

        node = klass.node
        if node.tag != nclass:
            continue

        ns_node = klass.rootNode.find(namespace)
        if ns_node is None or ns_node.get("name") != "Gdk":
            continue

        if node.get("parent") != "Event":
            continue

        if ctype == "GdkEvent":
            continue

        klass.generate(gir)
        gir.bound.add(ctype)


def _write_outputs(ada_path, c_path):
    """Write the generated Ada package buffer and C glue to disk."""
    with open(ada_path, "wb") as out:
        with open(c_path, "wb") as cout:
            gir.generate(out, cout)


def main():
    """Entry point of the binding generator.

    Parses the command line, builds the in-memory binding (enums,
    interfaces and widgets in that order), writes the Ada and C output
    files, and finally prints a summary of GIR entities that have no
    Ada binding yet.
    """
    global gir, gtkada

    options = _parse_command_line()

    gtkada = GtkAda(options.toml_dir)
    gir = GIR(options.gir_file)

    _set_copyright_headers()

    _emit_enums()
    _emit_interfaces()
    _emit_widgets()
    _emit_gdk_event_subclasses()

    _write_outputs(options.ada_outfile, options.c_outfile)

    gir.show_unbound()


if __name__ == "__main__":
    main()
