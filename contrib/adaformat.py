#!/usr/bin/env python3

"""
Various formatting classes for Ada code
"""

from __future__ import annotations

import re
import copy
from collections import namedtuple
from typing import Any, Optional

# A lot of subprograms below take a "lang" parameter, which indicates how
# values should be converted:
#
#     LANG should be one of:
#        "ada":  the value of the parameter is read from an Ada
#           value (as subprogram whose code is Ada) and passed to a
#           similar subprogram. No conversion needed.
#        "ada->c": all Ada values will be converted to their C equivalent,
#           since the target subprogram's code is written in C.
#        "c->ada": case of C callbacks: the value is passed from C to
#           an Ada subprogram in the user application.
#
#     As an example, here is what the types for a list of strings
#     would look like in all languages:
#
#           "ada"    -> String_List
#           "c->ada" -> chars_ptr_array_access (no bounds given by C)
#           "ada->c" -> chars_ptr_array (bounds will be ignored anyway,
#                         and it is simpler to pass this type).


# How to convert a value returned from C to Ada; returned by
# CType.convert_from_c() and CType.as_return().
#   ada_type       - name of the Ada type.
#   c_type         - name of the C type.
#   conversion     - conversion from C type to Ada type. The value is read
#                    from "%(var)s". It can also use "%(tmp)s" if a
#                    temporary variable is needed.
#   tmp_vars       - list of needed temporary variables (except for the one
#                    corresponding to "%(tmp)s").
#   out_c_type     - name of the C type, for "out" parameters. Often same
#                    as c_type.
#   out_conversion - conversion from out_c_type to the Ada type. Often same
#                    as conversion.
#
# `tmp_vars` is really a list[Local_Var], forward-referenced since Local_Var
# is defined later in this file; that's fine here since `type` aliases
# (PEP 695) are lazily evaluated.

ConvertTuple = namedtuple("ConvertTuple",
                          ['ada_type',
                           'c_type',
                           'conversion',
                           'tmp_vars',
                           'out_c_type',
                           'out_conversion'])

# convert_from_c()/as_return() return None instead of a ConvertTuple when
# there is no meaningful conversion (e.g. Callback, which never hands its
# value back to Ada).
type ConvertedValue = Optional[ConvertTuple]


class CodeCall(
    namedtuple(
        "CodeCall",
        ["call", "precall", "postcall", "tmpvars", "returnvar", "freecall"],
        # Every field but 'call' defaults to empty, to simplify construction
        defaults=[[], [], [], None, []],
    )
):
    """
    Data structure to wrap Ada -> C calls, with the following fields:
    call : Optional[str]
    precall: list[str] = []
    postcall: list[str] = []
    tmp_vars: list[Local_Var] = []
    returnvar: Optional[str]
    freecall: list[str] = []

    precall and postcall contain variable assignment statements
    to set up tmp_vars for call (without memory allocation)
    call is one statement, or None
    precall and postcall are executed iff call is executed
    This is relevant if a function wraps [call] in a guard

    freecall is called unconditionally to free memory allocated
    in the declarative part
    (though only emitted for params with transfer_ownership=True)

    Example Ada code:
    declare
       $(tmpvars)
       [Internal C function]
    begin
       $(precall)
       Call ($(call), ...)
       (postcall)
       (freecall)
    end;
    """

    def code(self, include_freecall: bool = True) -> str:
        """Join precall/call/postcall(/freecall) into the Ada code to
        execute before any "return" statement (see call_to_string for
        that part). 'call' is None when the call expression is embedded
        directly into 'returnvar' instead of being its own statement.

        :param include_freecall: False when the caller fetches freecall
           separately (e.g. via Subprogram.freecall()), to avoid running
           the unconditional cleanup code twice.
        """
        result = "".join(self.precall)
        if self.call is not None:
            result += self.call + ";"
        result += "".join(self.postcall)
        if include_freecall:
            result += "".join(self.freecall)
        return result

default_values={
    "System.Address":         "System.Null_Address",
    "Gtkada.Types.Chars_Ptr": "Gtkada.Types.Null_Ptr",
    "Guint":                  "0",
}

class CType(object):
    """Describes the types in the various cases where they can be used.

    A type applies either to an Ada subprogram written in Ada, or to an
    Ada subprogram implemented via a pragma Import. The latter case is
    abbreviated to a "c" subprogram below.

    For returned values, various pieces of information are needed, as a
    ConvertTuple (see its own comment near the top of this file for the
    full field list):
           ConvertTuple(ada_type, c_type, conversion, tmp_vars, ...)
    They are used as:
           function ... (...) return ada_type is
               function ... (...) return c_type;
               pragma Import (C, ..., "...");
               Tmp : c_type;
               tmp_vars;
           begin
               ...;   --  pre-call code
               Tmp := ... (...);
               ...;   --  post-call code
               return <conversion % Tmp>
           end;
    In the example above, "Tmp" is only created if there is some post-call
    code, otherwise we avoid the temporary variable.
    The variable "Tmp" is automatically added, and does not need to
    be specified manually in tmp_vars.

    if conversion contains the string "%(tmp)s", then we always use a
    temporary variable of type ada_type. This is used for instance when the
    variable is initialized through a procedure call rather than a function
    call.
           function ... (...) return ada_type is
               function ... (...) return c_type;
               pragma Import (C, ..., "...")
               Tmp_Result : ada_type;
               tmp_vars;
           begin
               ...   --  pre-call code
               conversion % {"var":..., "tmp":"Tmp_Result"};  -- proc call
               ...   --  post-call code
               return Tmp_Result;
           end;
    The variable "Tmp_Result" is automatically added, and does not need to
    be specified manually in tmp_vars.

    conversion will contain a single %s which will be replaced by the
    name of the temporary variable that holds the result of the call
    to the function.
    """

    def __init__(self, ada: str, property: Optional[str]):
        self.set_ada_name(ada)
        self.property = property
        self.default_record_field_value = None

        # Used for default values where applicable
        self.null_value = None

        self.is_ptr = False
        self.is_constant = False

        self.cleanup = None
        # If set, a tmp variable is created to hold the result of convert
        # during the call, and is then free by calling this cleanup. Use
        # "%s" as the name of the variable.

        self.isArray = False

        # In some cases, Ada provides a special value for a parameter that
        # indicates that NULL should be passed to C. Such a test is only done
        # when allow_none is True. val_or_null is then a function in charge
        # of converting the value to a System.Address unless it is equal to
        # a specific null value.

        self.allow_none = False
        self.val_or_null = None

        # GIR ownership kind: none, container (elements remain borrowed), full.

        self.transfer_ownership = "none"

    def set_ada_name(self, ada: str):
        self.ada = ada  # Fully qualified Ada type
        self.param = ada  # type as parameter
        self.cparam = ada  # type for Ada subprograms binding to C

    def convert_from_c(self) -> ConvertedValue:
        """How to convert the value returned from C to Ada. See ConvertTuple
        for what each field means.
        """
        return ConvertTuple(
            ada_type=self.param,
            c_type=self.cparam,
            conversion="%(var)s",
            tmp_vars=[],
            out_c_type=self.cparam,
            out_conversion="%(var)s",
        )

    def convert_from_c_add_with(self, pkg: Package, specs: bool = False):
        """Add the "with" statements needed to do the conversion stated
        in convert_from_c().
        """
        pass

    def convert_to_c(self, pkg: Optional[Package] = None) -> str:
        """How to convert from Ada parameter to C parameter. If it uses %(tmp)s,
        we assume the converter sets the value of the temporary variable
        itself.
        It can also use %(var)s which will be substituted by the name of the
        parameter.
        Otherwise, it is used as " Tmp := <convert>".
        It might be necessary to also override add_with() to add the
        necessary with statements.
        """

        if self.allow_none and self.val_or_null:
            self.cparam = "System.Address"
            return "%s (%%(var)s'Address)" % self.val_or_null
        else:
            return "%(var)s"

    def direct_c_map(self) -> bool:
        """Whether the parameter can be passed as is to C"""
        return self.convert_to_c() == "%(var)s"

    def as_property(self) -> Optional[str]:
        """The type to use for the property"""
        return self.property

    def as_return(self, pkg: Optional[Package] = None) -> ConvertedValue:
        """See ConvertTuple for a description of the returned fields"""

        returns = self.convert_from_c()

        if returns and pkg:
            # Avoid full dotted notation when inside the package itself
            return returns._replace(
                ada_type=returns.ada_type.replace("%s." % pkg.name, ""),
                c_type=returns.c_type.replace("%s." % pkg.name, ""),
            )
        else:
            return returns

    def record_field_type(self, pkg=None) -> str:
        """The type to use when self is used in a record.
        [pkg] should be the current package, to avoid fully qualified name
        that reference that package.
        """
        return self.as_c_param(pkg=pkg)

    def as_ada_param(self, pkg: Package) -> str:
        """Converts self to a description for an Ada parameter to a
        subprogram.
        `pkg` is the package in which we insert the name. It is used to
        avoid qualified name when in the same package
        """
        return self.param.replace("%s." % pkg.name, "")

    def as_c_param(self, pkg: Optional[Package] = None) -> str:
        """Returns the C type (as a parameter to a subprogram that imports
        a C function)
        """
        if pkg:
            return self.cparam.replace("%s." % pkg.name, "")
        else:
            return self.cparam

    def _access_param_as_call(
        self, name: str, returns: ConvertedValue, tmpvars: list[Local_Var]
    ) -> CodeCall:
        """How to pass an "access T" parameter to C.

        Such a parameter is a pointer to the caller's own variable, and C
        documents a null as "the caller does not want this output". It is
        therefore never copied through a local variable: C is handed the
        pointer itself, so that a null reaches C unchanged.
        """

        conv = returns and returns.out_conversion

        if not conv or conv == "%(var)s":
            # C uses the very same type: no temporary at all.
            return CodeCall(call=name, precall=[], postcall=[], tmpvars=tmpvars)

        # C uses a different type, so one temporary is unavoidable. C is
        # given its address only when the caller did ask for the output, and
        # the conversion back is guarded likewise: C leaves the temporary
        # untouched when it is handed a null.

        assert "%(tmp)s" not in conv, "Cannot convert 'access' parameter %s" % name

        tmp = "Tmp_%s" % name
        acc = "Acc_%s" % name

        return CodeCall(
            call=acc,
            precall=[],
            postcall=[
                "if %s /= null then %s.all := %s; end if;"
                % (name, name, conv % {"var": tmp})
            ],
            tmpvars=[
                Local_Var(
                    name=tmp,
                    type=returns.out_c_type,
                    aliased=True,
                    # C need not write the temporary at all, for instance when
                    # the function returns False. Never convert a stale value.
                    default=default_values.get(returns.out_c_type, ""),
                ),
                Local_Var(
                    name=acc,
                    type="access %s" % returns.out_c_type,
                    constant=True,
                    default="(if %s /= null then %s'Access else null)" % (name, tmp),
                ),
            ]
            + tmpvars,
        )

    def as_call(
        self,
        name: str,
        pkg: Package,
        wrapper: str = "%s",
        lang: str = "ada",
        mode: str = "in",
        value: Optional[str] = None,
        is_temporary_variable: bool = True,
    ) -> CodeCall:
        """'name' represents a parameter of type 'self'.
        'pkg' is the Package instance in which the call occurs.
        'wrapper' is used in the call itself, and %s is replaced by the
           name of the variable (or the temporary variable).
        'mode' is the mode for the Ada subprogram, and is automatically
           converted when generating a subprogram as a direct C import.
        :param is_temporary_variable: should be true if the corresponding
           variable is a variable local to the subprogram, as opposed to a
           parameter. In this case, we can sometimes avoid creating a second
           temporary variable, thus increasing efficiency.
        Returns an instance of CodeCall.
        See comments at the beginning of this package for valid LANG values
        """
        assert lang in ("ada", "c->ada", "ada->c")
        assert mode in ("in", "out", "access", "not null access", "access constant", "in out"), (
            "Incorrect mode: %s" % mode
        )

        if lang == "ada":
            return CodeCall(
                call=wrapper % name, precall=[], postcall=[], tmpvars=[]
            )

        elif lang == "ada->c":
            returns = self.convert_from_c()
            ret = returns and returns.conversion

            additional_tmp_vars = [] if not returns else returns.tmp_vars

            if (mode == "access" or mode == "not null access") and not is_temporary_variable:
                return self._access_param_as_call(
                    name=name, returns=returns, tmpvars=additional_tmp_vars
                )

            # An "out" parameter for an enumeration requires a temporary
            # variable: Internal(Enum'Pos(Param)) is invalid
            # Unless we are already using a temporary variable.

            if ret and ret != "%(var)s" and mode != "in" and not is_temporary_variable:

                tmp = "Tmp_%s" % name

                if mode in ("out", "access"):
                    tmpvars = [
                        Local_Var(name=tmp, type=returns.out_c_type, aliased=True)
                    ]
                else:
                    tmpvars = [
                        Local_Var(
                            name=tmp,
                            type=returns.out_c_type,
                            aliased=True,
                            default=self.convert_to_c() % {"var": name},
                        )
                    ]

                if "%(tmp)s" in ret:
                    tmp2 = "Tmp2_%s" % name
                    tmpvars += [Local_Var(name=tmp2, type=returns.out_c_type)]
                    postcall = "%s; %s := %s;" % (
                        returns.out_conversion % {"var": tmp, "tmp": tmp2},
                        name,
                        tmp2,
                    )
                else:
                    postcall = "%s := %s;" % (
                        name,
                        returns.out_conversion % {"var": tmp},
                    )

                call = CodeCall(
                    call=wrapper % tmp,
                    precall=[],
                    postcall=[postcall],
                    tmpvars=tmpvars + additional_tmp_vars,
                )

            elif "%(tmp)" in self.convert_to_c():
                # The conversion sets the temporary variable itself
                tmp = "Tmp_%s" % name
                call = CodeCall(
                    call=wrapper % tmp,
                    precall=[self.convert_to_c() % {"var": name, "tmp": tmp}],
                    postcall=[],
                    freecall=[self.cleanup % tmp],
                    tmpvars=[Local_Var(name=tmp, type=self.cparam)] + [],
                )

            elif self.cleanup:
                tmp = "Tmp_%s" % name
                conv = self.convert_to_c() % {"var": name}

                # Initialize the temporary variable with a default value, in
                # case it is an unconstrained type (a chars_ptr_array for
                # instance)
                call = CodeCall(
                    call=wrapper % tmp,
                    precall=[],
                    postcall=[],
                    freecall=[self.cleanup % tmp],
                    tmpvars=[
                        Local_Var(name=tmp, type=AdaType(self.cparam), default=conv)
                    ],
                )

            else:
                conv = self.convert_to_c() % {"var": name}
                call = CodeCall(
                    call=wrapper % conv, precall=[], postcall=[], tmpvars=[]
                )

            return call

        elif lang == "c->ada":
            ret = self.convert_from_c()
            self.convert_from_c_add_with(pkg=pkg)

            # Do we need a temporary variable ?
            # An "out" parameter for an enumeration requires a temporary
            # variable: Internal(Enum'Pos (Param)) is invalid

            ret_convert = ret and ret.conversion

            if ret_convert and ret_convert != "%(var)s" and mode != "in":
                tmp = "Tmp_%s" % name
                tmpvars = [Local_Var(name=tmp, type=self.ada)] + ret.tmp_vars

                if "%(tmp)s" in ret_convert:
                    tmp2 = "Tmp2_%s" % name
                    tmpvars += [Local_Var(name=tmp2, type=self.cparam)]
                    postcall = "%s; %s := %s;" % (
                        ret_convert % {"var": tmp, "tmp": tmp2},
                        name,
                        tmp2,
                    )
                else:
                    postcall = "%s := %s;" % (
                        name,
                        self.convert_to_c() % {"var": tmp},
                    )

                return CodeCall(
                    call=wrapper % tmp, precall=[], postcall=[postcall], tmpvars=tmpvars
                )

            else:
                return CodeCall(
                    call=wrapper % (ret.conversion % {"var": name}),
                    precall=[],
                    postcall=[],
                    tmpvars=ret.tmp_vars,
                )

    def add_with(self, pkg: Package, specs: bool = False):
        """Add required withs for this type"""
        pkg.add_with(package_name(self.ada))

        if self.allow_none and self.val_or_null:
            base = self.val_or_null
            pkg.add_with(package_name(base), specs=specs)

    def copy(self):
        """Return a copy of self, possibly modifying some properties."""
        return copy.deepcopy(self)

    def null_name(self) -> str:
        '''
        Name of a dedicated null object exists for [type] if it exists, else ""
        '''
        return ""

    def print_ownership_comment(self):
        '''
        Whether we need the comment about transfer-ownership
        '''
        return False


class RecordFieldCustomType(CType):

    def __init__(self, ada: str, property: Optional[str] = None):
#        CType.__init__(self, ada, property)
        self.ada = None
        self.default_record_field_value = None
        self.fieldtype = ada

    def record_field_type(self, pkg=None) -> str:
        return self.fieldtype

    def add_with(self, pkg: Package, specs: bool = False):
        pass


class CBoolean(CType):
    """C99 _Bool, distinct from GLib's int-sized gboolean."""

    def __init__(self):
        super().__init__("Boolean", "Glib.Properties.Property_Boolean")
        self.cparam = "Interfaces.C.C_bool"

    def convert_from_c(self) -> ConvertedValue:
        return super().convert_from_c()._replace(
            conversion="Boolean (%(var)s)",
            out_conversion="Boolean (%(var)s)",
        )

    def convert_to_c(self) -> str:
        return self.cparam + " (%(var)s)"

    def convert_from_c_add_with(self, pkg: Package, specs: bool = False):
        pkg.add_with("Interfaces.C", specs=specs, do_use=False)


class Enum(CType):

    def __init__(self, ada: str, property: Optional[str] = None):
        base = ada[ada.rfind(".") + 1 :] or ada
        if property is None:
            CType.__init__(self, ada, "Gtk.Enums.Property_%s" % base)
        else:
            CType.__init__(self, ada, property)

        if self.ada.lower() == "boolean":
            self.cparam = "Glib.Gboolean"
        else:
            # Do not convert enumerations to integers. We want to pass the
            # associated literal in case the enumeration in C does not start
            # at 0, or as holes in the series.
            self.cparam = self.ada

    def convert_from_c(self) -> ConvertedValue:
        if self.ada.lower() == "boolean":
            if self.ada == "Boolean":
                # Do not use Boolean'Val for more flexibility, in case C
                # returns another value than 0 and 1 (as is the case for
                # gtk_status_icon_position_menu on OSX for instance).
                conv = "%(var)s /= 0"
            else:
                conv = "%s'Val (%%(var)s)" % self.ada
            return ConvertTuple(
                ada_type=self.param,
                c_type=self.cparam,
                conversion=conv,
                tmp_vars=[],
                out_c_type=self.cparam,
                out_conversion=conv,
            )
        else:
            return super(Enum, self).convert_from_c()

    def convert_to_c(self) -> str:
        if self.ada.lower() == "boolean":
            return "%s'Pos (%%(var)s)" % self.ada
        else:
            return super(Enum, self).convert_to_c()

    def record_field_type(self, pkg=None) -> str:
        if pkg:
            return self.ada.replace("%s." % pkg.name, "")
        else:
            return self.ada

    @staticmethod
    def register_ada_decl(pkg, ctype, ada=None):
        """Register an enumeration type.
        :param pkg: is the name of the current package in which the enumeration
        will be defined.
        """

        # Compute the Ada name automatically if needed.
        if not ada:
            ada = naming.type(name="", cname=ctype).ada

        full_name = "%s.%s" % (pkg, ada)
        t = Enum(full_name, "%s.Property_%s" % (pkg, ada))
        naming.add_type_exception(cname=ctype, type=t)

        # Add the special cases for properties that GIR file use
        t = ctype.replace("Pango", "Pango.").replace("Gdk", "Gdk.")
        naming.girname_to_ctype[t] = ctype


class GObject(CType):

    def __init__(
        self,
        ada: str,
        userecord: bool = True,
        allow_none: bool = False,
        classwide: bool = False,
    ):
        CType.__init__(self, ada, "Glib.Properties.Property_Object")
        # The C-side rendering is just an opaque pointer, so callers in
        # ``ada->c`` / ``c->ada`` mode do *not* need to with the Ada
        # package that defines ``self.ada`` (see
        # ``Subprogram.add_withs_for_subprogram``).
        self.cparam = "System.Address"
        self.is_ptr = False
        self.classwide = classwide  # Parameter should include "'Class"
        self.userecord = userecord  # Parameter should be "access .._Record"
        self.allow_none = allow_none
        # When ada_access_root is true the access type lives in a namespace
        # root package (e.g. Gdk.Gdk_Display) while the tagged record type
        # stays in the child package (Gdk.Display.Gdk_Display_Record).
        # record_ada holds that child-package name so that _Record references
        # strip correctly within the defining package body.
        self.record_ada = None
        self.null_value = 'null'

    def _record_ada_name(self) -> str:
        """Fully-qualified Ada name to use when building '_Record' references."""
        return (
            self.record_ada if self.record_ada is not None else "%s_Record" % self.ada
        )

    def convert_from_c(self) -> ConvertedValue:
        stub = "Stub_%s" % (base_name(self.ada),)
        record_name = self._record_ada_name()

        if self.ada == "Glib.Object.GObject":
            conv = "Get_User_Data (%%(var)s, %s)" % stub
        else:
            conv = "%s (Get_User_Data (%%(var)s, %s))" % (self.ada, stub)

        return ConvertTuple(
            ada_type=self.param,
            c_type=self.cparam,
            conversion=conv,
            tmp_vars=[Local_Var(stub, AdaType(record_name, in_spec=False))],
            out_c_type=self.cparam,
            out_conversion=conv,
        )

    def convert_to_c(self) -> str:
        if self.allow_none:
            return "Get_Object_Or_Null (GObject (%(var)s))"
        else:
            return "Get_Object (%(var)s)"

    def as_ada_param(self, pkg) -> str:
        if self.userecord:
            prefix = "" if self.allow_none else "not null "
            record_name = self._record_ada_name()

            if self.classwide:
                self.param = "%saccess %s'Class" % (prefix, record_name)
            else:
                self.param = "%saccess %s" % (prefix, record_name)

        return super(GObject, self).as_ada_param(pkg)

    def add_with(self, pkg: Package, specs: bool = False):
        super(GObject, self).add_with(pkg=pkg, specs=specs)

        # Conversion helpers for ada_access_root types instantiate stubs of
        # the tagged record type (e.g. Gdk.Display.Gdk_Display_Record) inside
        # generated bodies, so the record package is needed there.
        if self.record_ada is not None:
            pkg.add_with(package_name(self.record_ada), specs=False, do_use=False)

    def copy(self):
        result = CType.copy(self)
        return result

    def print_ownership_comment(self):
        return True


class Tagged(GObject):
    """Tagged types that map C objects, but do not derive from GObject"""

    def null_name(self) -> str:
        """Name of the Null_<Type> constant declared in this boxed type's
        own package (see GIRClass.generate's ``is_boxed`` branch). For
        example, Gresource (Glib.C_Boxed with null record) declares
        Null_Gresource in glib-resource.ads.

        Note: Fundamental (a Tagged subclass) does not actually get a
        Null_<Type> constant -- it uses Ada.Finalization.Controlled
        ref-counting instead -- so this only makes sense for genuinely
        boxed (is_boxed) instances.
        """
        return "Null_%s" % base_name(self.ada)

    def convert_from_c(self) -> ConvertedValue:
        return ConvertTuple(
            ada_type=self.param,
            c_type=self.cparam,
            conversion="From_Object (%(var)s)",
            tmp_vars=[],
            out_c_type=self.cparam,
            out_conversion="From_Object (%(var)s)",
        )

    def convert_to_c(self) -> str:
        return "Get_Object (%(var)s)"

    def as_ada_param(self, pkg) -> str:
        # Make sure to bind as a CType here, not as a GOBject
        return CType.as_ada_param(self, pkg)

    def print_ownership_comment(self):
        return True


class Fundamental(Tagged):
    """Tagged types that map C fundamental objects"""

    def convert_from_c(self) -> ConvertedValue:
        if self.transfer_ownership != "none":
            c = "From_Object_Full_Ownership (%(var)s)"
        else:
            c = "From_Object_None_Ownership (%(var)s)"

        return ConvertTuple(
            ada_type=self.param,
            c_type=self.cparam,
            conversion=c,
            tmp_vars=[],
            out_c_type=self.cparam,
            out_conversion=c,
        )


class UTF8(CType):

    def __init__(self):
        CType.__init__(self, "UTF8_String", "Glib.Properties.Property_String")
        self.cparam = "Gtkada.Types.Chars_Ptr"
        self.cleanup = "Free (%s);"
        self.null_value = '""'

    def convert_from_c(self) -> ConvertedValue:
        conv = "Gtkada.Bindings.Value_Allowing_Null (%(var)s)"

        if self.transfer_ownership != "none":
            conv = "Gtkada.Bindings.Value_And_Free (%(var)s)"

        return ConvertTuple(
            ada_type=self.param,
            c_type=self.cparam,
            conversion=conv,
            tmp_vars=[],
            out_c_type=self.cparam,
            out_conversion=conv,
        )

    def convert_from_c_add_with(self, pkg, specs=False):
        if pkg:
            pkg.add_with("Gtkada.Bindings", specs=specs, might_be_unused=True)
            pkg.add_with("Gtkada.Types", specs=specs)

    def convert_to_c(self) -> str:
        if self.allow_none:
            return (
                '%(tmp)s := '
                + '(if %(var)s = "" '
                + 'then Gtkada.Types.Null_Ptr '
                + 'else New_String (%(var)s)'
                + ');'
            )
        else:
            return "New_String (%(var)s)"

    def add_with(self, pkg: Package, specs: bool = False):
        super(UTF8, self).add_with(pkg)
        pkg.add_with("Gtkada.Types", specs=specs, might_be_unused=True)


class UTF8_Output(UTF8):
    """A char** output whose length is chosen by the C callee."""

    def __init__(self):
        super().__init__()
        self.set_ada_name("Ada.Strings.Unbounded.Unbounded_String")
        self.cparam = "Gtkada.Types.Chars_Ptr"
        self.null_value = "Ada.Strings.Unbounded.Null_Unbounded_String"

    def convert_from_c(self) -> ConvertedValue:
        result = super().convert_from_c()
        conv = "Ada.Strings.Unbounded.To_Unbounded_String (%s)" % result.conversion
        return result._replace(conversion=conv, out_conversion=conv)

    def convert_to_c(self) -> str:
        return super().convert_to_c().replace(
            "%(var)s", "Ada.Strings.Unbounded.To_String (%(var)s)"
        )


class SignalName(UTF8):
    """
    A special kind of utf8 used for signal names
    """

    def __init__(self):
        super(SignalName, self).__init__()
        self.set_ada_name("Glib.Signal_Name")
        self.cparam = "Gtkada.Types.Chars_Ptr"

    def convert_to_c(self) -> str:
        return "New_String (String (%(var)s))"


class UTF8_List(CType):

    def __init__(self):
        CType.__init__(self, "GNAT.Strings.String_List", "")
        self.cparam = "Gtkada.Types.chars_ptr_array"
        self.cleanup = "Gtkada.Types.Free (%s);"
        self.null_value = '(1..0 => null)'

    def convert_from_c(self) -> ConvertedValue:
        # Use a temporary variable to store the result of To_String_List,
        # because in some cases the result will need to be freed. For instance,
        # when a callback from C receives a list of strings as
        # chars_ptr_array_access, we create a temporary String_List to call the
        # Ada callback, and then need to free the temporary String_List.

        # Pass the pointer through so the helper can map NULL to an empty
        # list, even when the GIR omits a nullable annotation.
        conv = "To_String_List (%(var)s)"

        if self.transfer_ownership == "container":
            conv = "To_String_List_And_Free (%(var)s, Free_Elements => False)"
        elif self.transfer_ownership == "full":
            conv = "To_String_List_And_Free (%(var)s)"

        return ConvertTuple(
            ada_type=self.param,
            c_type="chars_ptr_array_access",
            conversion=conv,
            tmp_vars=[],
            out_c_type="chars_ptr_array_access",
            out_conversion=conv,
        )

    def record_field_type(self, pkg=None) -> str:
        return "Gtkada.Types.char_array_access"

    def convert_to_c(self) -> str:
        return "From_String_List (%(var)s)"

    def add_with(self, pkg: Package, specs: bool = False):
        super(UTF8_List, self).add_with(pkg=pkg)
        pkg.add_with("GNAT.Strings", specs=True)
        pkg.add_with("Gtkada.Bindings", specs=specs, might_be_unused=True)


class Record(CType):

    def __init__(
        self,
        ada: str,
        property: Optional[str] = None,
        val_or_null: Optional[str] = None,
    ):
        """
        :param val_or_null: if specified, and the null constant is passed
          as a parameter, then System.Null_Address is passed to C. If
          unspecified, any value passed by the user is given as is to C.
        """

        if property is None:
            CType.__init__(self, ada, "Glib.Properties.Property_Boxed")
        else:
            CType.__init__(self, ada, property)

        self.val_or_null = val_or_null

        # Do not change self.cparam: when passing a read-only parameter to
        # C, GNAT will automatically pass the address of the record
        self.cparam = ada

    def convert_from_c(self) -> ConvertedValue:
        conv = "%(var)s.all"  # convert C -> Ada,
        if self.transfer_ownership != "none":
            conv = "From_Object_Free (%(var)s)"

        tmp_c_type = "access %s" % self.ada
        if self.is_ptr:
            if self.is_constant:
                tmp_c_type="access constant %s" % self.ada

        return ConvertTuple(
            ada_type=self.ada,
            c_type=tmp_c_type,
            conversion=conv,
            tmp_vars=[],
            out_c_type=self.ada,
            out_conversion="%(var)s",
        )

    def convert_to_c(self) -> str:
        if self.allow_none and self.val_or_null:
            self.cparam = "System.Address"
            return "%s (%%(var)s'Address)" % self.val_or_null
        else:
            return "%(var)s"

    @staticmethod
    def register_ada_record(pkg, ctype, ada=None):
        """Register a <record> type.
        [pkg] is the name of the current package in which the enumeration
        will be defined.
        """

        adaname = base_name(ada or naming.type(name="", cname=ctype).ada)
        full_name = "%s.%s" % (pkg, adaname)
        t = Record(full_name)
        naming.add_type_exception(cname="%s*" % ctype, type=t)
        naming.add_type_exception(cname=ctype, type=t)


class Proxy(CType):

    def __init__(
        self,
        ada: str,
        property: Optional[str] = None,
        val_or_null: Optional[str] = None,
        default_record_field: Optional[str] = None,
    ):
        """:param val_or_null: is used when GIR indicates the parameter has
        allow-none=1, and is used to test whether we should pass NULL
        to C or a pointer to the Ada data.

        :param str default_record_field: the default value to set in record
           type declarations for fields of that type. No default value set
           if this is None.
        """

        if property is None:
            CType.__init__(self, ada, "Glib.Properties.Property_Boxed")
        else:
            CType.__init__(self, ada, property)

        self.val_or_null = val_or_null
        self.default_record_field_value = default_record_field

    def record_field_type(self, pkg=None) -> str:
        if self.isArray and self.array_fixed_size is not None:
            return "%s (1 .. %s)" % (self.as_c_param(pkg=pkg), self.array_fixed_size)
        elif self.is_ptr or self.isArray:
            return "access %s" % self.as_c_param(pkg=pkg)
        else:
            return self.as_c_param(pkg=pkg)


class Callback(CType):

    def __init__(self, ada: str):
        CType.__init__(self, ada, "")
        self.cparam = "System.Address"

    def __repr__(self) -> str:
        return "<Callback %s>" % self.ada

    def as_ada_param(self, pkg: Package) -> str:
        prefix = "" if self.allow_none else "not null "
        return prefix + super().as_ada_param(pkg)

    def convert_from_c(self) -> ConvertedValue:
        # Never return such a callback to Ada (because in fact we are pointing
        # to a function in one of the bodies of GtkAda, not the actual user
        # callback.
        return None

    def convert_to_c(self) -> str:
        return "%(var)s'Address"


class Interface(CType):

    def __init__(self, ada: str):
        CType.__init__(self, ada, "Glib.Properties.Property_Interface")
        self.cparam = ada
        self.is_ptr = False

    def null_name(self) -> str:
        """Name of the Null_<Type> constant declared in this interface's
        own package (see GIRClass.generate's ``is_interface`` branch).
        Computed rather than cached, so it stays correct across a later
        set_ada_name() call.
        """
        return "Null_%s" % base_name(self.ada)


class List(CType):

    def __init__(self, ada: str):
        CType.__init__(self, ada, "Glib.Properties.Property_Object")
        self.__adapkg = ada[: ada.rfind(".")]
        self.cparam = "System.Address"
        self.is_ptr = False

    def convert_from_c(self) -> ConvertTuple:
        conv = "%s.Set_Object (%%(tmp)s, %%(var)s)" % self.__adapkg
        return ConvertTuple(  # Use %(tmp)s so forces the use of temporary var.
            ada_type=self.param,
            c_type=self.cparam,
            conversion=conv,
            tmp_vars=[],
            out_c_type=self.cparam,
            out_conversion=conv,
        )

    @staticmethod
    def register_ada_list(pkg, ada, ctype, single=False):
        """Register a list of GObject instantiated in Ada"""
        if single:
            gtype = "GSlist"
            name = "SList"
        else:
            gtype = "Glist"
            name = "List"

        listCname = "%s%s" % (ctype, name)  # Default list name
        ada = ada or naming.type(cname=listCname).ada

        t = List("%s.%s.%s" % (pkg, ada, gtype))
        naming.add_type_exception(listCname, t)

    def convert_to_c(self) -> str:
        return "%s.Get_Object (%%(var)s)" % self.__adapkg

    def add_with(self, pkg: Package, specs: bool = False):
        # A list comes from an instantiation (pkg.instance.glist), so we need
        # to skip backward two "."
        p = self.ada.rfind(".")
        if p != -1:
            p = self.ada[:p].rfind(".")
            if p != -1:
                pkg.add_with(self.ada[:p], specs=True)


class AdaType(CType):

    def __init__(
        self,
        adatype: str,
        pkg: Optional[Package] = None,
        in_spec: bool = True,
        ctype: str = "",
        convert: str = "%(var)s",
    ):
        """The 'adatype' type is represented as 'ctype' for subprograms
        that import C functions. The parameters of that type are converted
        from Ada to C by using 'convert'. 'convert' must use '%s' once
        to indicate where the name of the parameter should go
        """
        CType.__init__(self, adatype, "")
        self.param = adatype
        self.cparam = ctype or adatype
        self.__convert = convert
        self.cleanup = None
        self.is_ptr = adatype.startswith("access ")

        # ??? Why do we need to call this explicitly ?
        if pkg:
            self.add_with(pkg)

    def convert_to_c(self) -> str:
        return self.__convert

    def get_default(self) -> str:
        return default_values.get(self.cparam, "")


class AdaTypeArray(CType):
    """An array of scalar types"""

    def __init__(self, adatype: str):
        CType.__init__(self, adatype, "")
        self.param = "%s_Array" % naming.case(adatype)
        self.cparam = "System.Address"
        self.isArray = True

    def convert_to_c(self) -> str:
        return "%(var)s'Address"

    def convert_from_c(self) -> ConvertTuple:
        # ??? This implementation is specialized for the Gtk.Clipboard pkg,
        # which is the only place where we use it
        c = (
            "Atom_Arrays.To_Array "
            + "(Atom_Arrays.Convert (%(var)s), Integer (N_Atoms))"
        )

        return ConvertTuple(
            ada_type=self.param,
            c_type=self.cparam,
            conversion=c,
            tmp_vars=[],
            out_c_type=self.cparam,
            out_conversion=c,
        )

    def record_field_type(self, pkg=None) -> str:
        if self.isArray and self.array_fixed_size is not None:
            return "%s (1 .. %s)" % (self.as_ada_param(pkg=pkg), self.array_fixed_size)
        else:
            return self.as_c_param(pkg=pkg)


class AdaNaming(object):

    def __init__(self):
        self.cname_to_adaname: dict[str, str] = {}  # c methods to Ada subprograms
        self.girname_to_ctype: dict[str, str] = {}  # gir names to C types
        self.exceptions: dict[str, str] = {}  # naming exceptions
        self.type_exceptions: dict[str, CType] = {}  # C types to CType instances

    def add_type_exception(self, cname, type, override=False):
        """Declares a new type exception for <cname>, unless one already exists
        """
        assert isinstance(type, CType)
        if override or cname not in self.type_exceptions:
            self.type_exceptions[cname] = type

    def add_cmethod(self, cname, adaname):
        """Register the mapping from c method's name to Ada subprogram.
        This is used to replace C function names in the documentation
        with their Ada equivalent"""
        self.cname_to_adaname[cname] = adaname

    def add_girname(self, girname, ctype, override=False):
        """Maps a GIR's "name" attribute to its matching C type.
        This is used to resolve such names in the documentation and in
        properties types.
        """
        if override or girname not in self.girname_to_ctype:
            self.girname_to_ctype[girname] = ctype

    def ctype_from_girname(self, girname) -> str:
        """Return the C type corresponding to a GIR name"""

        if not girname:
            return ""
        elif girname.startswith("Gdk") or girname.startswith("Gtk"):
            default = girname
        else:
            default = "Gtk%s" % girname

        return self.girname_to_ctype.get(girname, default)

    def adamethod_name(self, cname, warning_if_not_found=True) -> str:
        """Return the ada name corresponding to the C method's name"""
        try:
            return self.cname_to_adaname[cname]
        except KeyError:
            if warning_if_not_found and cname.lower().startswith("gtk_"):
                print("Name quoted in doc has no Ada binding: %s" % cname)
            self.cname_to_adaname[cname] = cname  # Display warning once only
            return cname

    def case(self, name, protect=True) -> str:
        """Return the proper casing to use for 'name', taking keywords
        into account. This is for packages.
        """
        name = self.__camel_case_to_ada(name.replace("-", "_")).title()
        # Remove trailing underscores at end
        name = name.rstrip("_")

        if protect:
            return self.protect_keywords(name)
        else:
            return name

    def protect_keywords(self, name) -> str:
        return ".".join(self.exceptions.get(n, n) for n in name.split("."))

    def __camel_case_to_ada(self, name) -> str:
        """Converts a name with CamelCase to Camel_Case"""

        if not name:
            return name

        # Insert '_' between each [lower][UPPER]
        return re.sub(r'([a-z0-9])([A-Z])', r'\1_\2', name)

    def __full_type_from_girname(self, girname):
        """Return the type description from a GIR name"""
        return self.type_exceptions.get(
            girname,  # First try GIR name as is in the table (gint, ...)
            self.type_exceptions.get(
                self.ctype_from_girname(girname),  # Else the C type
                # Else return the GIR name itself
                Proxy(self.__camel_case_to_ada(girname)),
            ),
        )

    def type(
        self,
        name="",
        cname=None,
        pkg=None,
        isArray=False,
        allow_none=False,
        userecord=True,
        useclass=True,
        array_fixed_size=None,
        transfer_ownership="none",
        const=False,
    ):
        """Build an instance of CType for the corresponding cname.
        A type a described in a .gir file

        :param pkg: an instance of Package, to which extra
           with clauses will be added if needed.
        :param allow_none: if True, then an empty string maps to a
           NULL pointer in C, rather than an empty C string. For a GObject,
           the parameter is passed as "access" rather than
           "not null access".
        :param use_record: is only used for GObject types.
        :param isArray: should be true for an array of the simple type
           'name'.
        :param array_fixed_size: if specified, this is the size of the
           array. The binding is different in this case, since we can't use
           a fat pointer.

        """

        if cname is None:
            cname = self.girname_to_ctype.get(name, None)

        if cname == "gchar**" or name == "array_of_utf8" or name == "array_of_filename":
            t = UTF8_List()
        elif name == "array_of_guint8":
            t = AdaTypeArray("guint8")
            isArray = True
        elif cname in ("gint**", "int**") or name in (
            "array_of_gint",
            "array_of_guint",
            "array_of_gint8",
            "array_of_guint8",
            "array_of_guint16",
        ):
            t = AdaTypeArray("gint")
            isArray = True
        elif name in ("array_of_Gdk.Atom",):
            t = AdaTypeArray("Gdk_Atom")
            isArray = True
        elif name in ("array_of_Gdk.RGBA",):
            t = AdaTypeArray("Gdk.RGBA.Gdk_RGBA")
            isArray = True
        elif name in ("array_of_gdouble",):
            t = AdaTypeArray("gdouble")
            isArray = True
        elif name in ("array_of_gfloat",):
            t = AdaTypeArray("gfloat")
            isArray = True
        elif name in ("array_of_gchar",):
            t = AdaTypeArray("gchar")
            isArray = True
        elif name in ("array_of_gpointer",):
            t = AdaTypeArray("Glib.GPointer")
            isArray = True            
        elif cname == "void":
            return None
        elif name == "utf8" or cname == "gchar*" or cname == "char*":
            t = UTF8()
        elif name == "SignalName":
            t = SignalName()
        elif cname:
            # Check whether the C type, including trailing "*", maps
            # directly to an Ada type.
            # t = self.type_exceptions.get(
            #    cname,
            #    Proxy(self.__camel_case_to_ada(cname)))
            t = self.__full_type_from_girname(cname)
            is_ptr = False

            if t.ada[-1] == "*":
                # No, try without the trailing "*"
                t = self.__full_type_from_girname(cname[0:-1])

                if t.ada[-1] != "*":
                    is_ptr = True  # Yes, so we had a pointer
                else:
                    basename = cname[0:-1]  # Remove all "*"
                    if basename[-1] == "*":
                        basename = basename[0:-1]
                    t = self.__full_type_from_girname(basename)

            if not isinstance(t, GObject) and not isinstance(t, Interface):
                t.is_ptr = is_ptr
        else:
            t = self.__full_type_from_girname(name)
            t.is_ptr = cname and cname[-1] == "*"

        t = t.copy()
        t.isArray = isArray
        t.array_fixed_size = array_fixed_size
        t.classwide = useclass
        t.allow_none = allow_none
        t.userecord = userecord
        t.transfer_ownership = transfer_ownership
        t.is_constant = const

        # Needs to be called last, since the output might depend on all the
        # attributes set above

        if pkg:
            t.add_with(pkg)

        return t


naming = AdaNaming()


def max_length(iter):
    """Return the length of the longuest element in iter"""
    longuest = 0
    for f in iter:
        longuest = max(longuest, len(f))
    return longuest


def fill_text(text, prefix, length, firstLineLength=0) -> str:
    """Split TEXT on several lines (with a given max length and a prefix)."""

    line = ""
    result = []
    maxLen = firstLineLength or length - len(prefix)

    text = text.replace("\n\n", "\n<br>")

    # Do we have a list item ? If yes, preserve the indentation

    if text.lstrip().startswith("* "):
        line += text[: text.find("*")]

    for w in text.split():  # for each word (this loses whitespaces)
        if w.startswith("<br>"):
            result.append(line)
            maxLen = length - len(prefix)
            line = w[4:]

        elif len(line) + len(w) + 1 > maxLen:
            result.append(line)
            maxLen = length - len(prefix)
            line = w

        elif w:
            line += " " + w

    if line != "":
        result.append(line)

    return ("\n" + prefix).join(result)


def cleanup_doc(doc) -> str:
    """Replaces gtk-doc features in the doc with appropriate Ada
    equivalents.
    """

    def remargin_programlisting(content, margin=3) -> str:
        lines = content.splitlines()

        # Drop artificial outer blank lines from block delimiters.
        while lines and not lines[0].strip():
            lines.pop(0)
        while lines and not lines[-1].strip():
            lines.pop()

        if not lines:
            return ""

        common_indent = min(
            len(re.match(r" *", line).group(0)) for line in lines if line.strip()
        )

        remargined = []
        for line in lines:
            if line.strip():
                remargined.append((" " * margin + line[common_indent:]).rstrip())
            else:
                remargined.append("")

        return "\n".join(remargined)

    def replace_programlisting_content(content) -> str:
        return (
            "\n\n__PROGRAMLISTING__"
            + remargin_programlisting(content)
            + "__END_PROGRAMLISTING__"
        )

    def replace_programlisting(match) -> str:
        return replace_programlisting_content(match.group(1))

    def replace_gtkdoc_programlisting(match) -> str:
        content = match.group(1)
        lines = content.splitlines()

        if lines:
            language_match = re.match(
                r'^[ \t]*<!--\s*language\s*=\s*["\'][^"\']*["\']\s*-->[ \t]*(.*)$',
                lines[0],
            )
            if language_match:
                inline = language_match.group(1)
                rest = lines[1:]

                if inline:
                    next_indent = ""
                    for line in rest:
                        if line.strip():
                            next_indent = re.match(r"[ \t]*", line).group(0)
                            break
                    if next_indent:
                        inline = next_indent + inline.lstrip(" \t")
                    lines = [inline] + rest
                else:
                    lines = rest

                content = "\n".join(lines)

        return replace_programlisting_content(content)

    def replace_type(x) -> str:
        t = naming.type(x.group(1))
        t.userecord = False
        return t.ada

    # get_package might have been called before we had the XML node
    # from the Gir file, and therefore no doc for the package. We can
    # now override it, unless it came from binding.toml

    subp = re.compile(r"([\S_]+)\(\)")
    doc = subp.sub(lambda x: naming.adamethod_name(x.group(1)), doc)

    types = re.compile(r"#([\w_]+)")
    doc = types.sub(replace_type, doc)

    params = re.compile(r"@(?!param\b|return\b)([\w_]+)")
    doc = params.sub(lambda x: x.group(1).title(), doc)

    enums = re.compile(r"%([A-Z][\w_]+)")
    doc = enums.sub(lambda x: naming.adamethod_name(x.group(1)), doc)

    doc = (
        doc.replace("<emphasis>", "*")
        .replace("</emphasis>", "*")
        .replace("<literal>", "`")
        .replace("</literal>", "`")
        .replace("&nbsp;", " ")
        .replace("&percnt;", "%")
        .replace("&lt;", "<")
        .replace("&gt;", ">")
        .replace("&ast;", "*")
    )

    doc = re.sub("\n\n\n+", "\n\n", doc)

    doc = re.sub(
        "<informalexample>\s*(<programlisting>.*?</programlisting>)"
        "\s*</informalexample>",
        r"\1",
        doc,
        flags=re.DOTALL | re.MULTILINE,
    )

    doc = re.sub(
        r"\|\[(.*?)\]\|",
        replace_gtkdoc_programlisting,
        doc,
        flags=re.DOTALL | re.MULTILINE,
    )

    doc = re.sub(
        "<programlisting>(.*?)</programlisting>",
        replace_programlisting,
        doc,
        flags=re.DOTALL | re.MULTILINE,
    )

    return doc


def format_doc(doc, indent, separate_paragraphs=True, fill=True) -> str:
    """Transform the doc from a list of strings to a single string"""

    result = ""
    prev = ""

    # Make sure the doc is a list of paragraphs

    if not isinstance(doc, list):
        doc = [doc]

    # Cleanup the XML tags in each paragraph. This could result in
    # new paragraphs being created

    cleaned = []

    for d in doc:
        d = cleanup_doc(d)
        if fill:
            sections = re.split(
                r"(__PROGRAMLISTING__.*?__END_PROGRAMLISTING__)", d, flags=re.DOTALL
            )
            for section in sections:
                if not section:
                    continue
                if section.startswith("__PROGRAMLISTING__"):
                    cleaned.append(section)
                else:
                    cleaned.extend(section.rstrip().split("\n\n"))
        else:
            cleaned.append(d)

    prefix = "\n" + indent + "--"

    for index, d in enumerate(cleaned):

        # Separate paragraphs with an empty line, unless it is a markup
        # or we are at the end
        if separate_paragraphs:
            if prev != "" and not prev.lstrip().startswith("<"):
                result += prefix

        # d = d.rstrip()

        if d:
            if d.lstrip().startswith("__PROGRAMLISTING__"):
                if prev != "" and not separate_paragraphs:
                    result += prefix
                d = d.lstrip()[18:]
                d = re.sub(r"\n?__END_PROGRAMLISTING__\s*$", "", d)
                result += "".join((prefix + "  " + p).rstrip() for p in d.splitlines())
                if index + 1 < len(cleaned) and not separate_paragraphs:
                    result += prefix
            elif fill:
                result += prefix + " "
                result += fill_text(d, indent + "--  ", 79)
            else:
                result += "".join(prefix + " " + p for p in d.splitlines())

            prev = d

    if result and separate_paragraphs and result[0] == "\n":
        result = result[1:]

    return result


def box(name, indent="   ") -> str:
    return (
        indent
        + "-" * (len(name) + 6)
        + "\n"
        + indent
        + "-- "
        + name
        + " --\n"
        + indent
        + "-" * (len(name) + 6)
    )


def indent_code(code, indent=3, addnewlines=True) -> str:
    """Return code properly indented and split on several lines.
    These are heuristics only, not perfect.
    """
    body = code.strip()
    if not body:
        return ""

    if addnewlines:
        # Add newlines where needed, but preserve existing blank lines
        body = re.sub(r";(?!\s*\n)", ";\n", body)
        body = re.sub(
            r'("[^"]*")|(?<!and )then(?!\s*\n)',
            lambda m: m.group(1) if m.group(1) else "then\n",
            body,
        )
        body = re.sub(r"(?<!or )else(?!\s*\n)", "else\n", body)
        body = re.sub(r"declare", "\ndeclare", body)
        body = re.sub(r"exception when", "exception\nwhen", body)
        body = re.sub(r"\bdo\b", "do\n", body)
        body = re.sub(r"\n\s*\n+", "\n\n", body)
        # Handle Ada2012 if-expressions
        body = re.sub(r"\(if\s*(.*)\s*then\s*(.*)\s*else\s*(.*)\)", "\n(if \\1\nthen \\2\nelse \\3)", body)

    parent_count = 0
    result = ""

    in_else = False
    for line in body.splitlines():
        if line.find("--") != -1:
            eol_comment = line[line.find("--") :].strip()
            line = line[: line.find("--")]
        else:
            eol_comment = ""

        line = line.strip()

        if (
            line.startswith("end")
            or line.startswith("elsif")
            or line == "else"
            or line.startswith("begin") and not in_else
            or line.startswith("exception")
            or line.startswith("}")
        ):  # for C
            indent -= 3

        if line == "else":
            in_else = True
        elif line.startswith("end if") or line.startswith("declare"):
            in_else = False

        old_parent = parent_count
        parent_count = parent_count + line.count("(") - line.count(")")

        if not line:
            if eol_comment:
                result += " " * indent

        elif line[0] == "(":
            result += " " * (indent + 2)
            if parent_count > old_parent:
                indent += (parent_count - old_parent) * 3
        elif not old_parent:
            result += " " * indent
            if parent_count > old_parent:
                indent += (parent_count - old_parent) * 3
        else:
            if parent_count > old_parent:
                indent += (parent_count - old_parent) * 3
            result += " " * indent

        if old_parent > parent_count:
            indent -= (old_parent - parent_count) * 3

        result += line + eol_comment + "\n"

        if (
            (line.endswith("then") and not line.endswith("and then"))
            or line.endswith("loop")
            or (line.endswith("else") and not line.endswith("or else"))
            or line.endswith("begin")
            or line.endswith("{")
            or line.endswith("record")
            or line.endswith("is")
            or line.endswith("do")
            or line.endswith("declare")
            or line.startswith("exception")
            or line.startswith("when") and line.endswith('=>')
        ):
            indent += 3

        # Case of generic instantiation:
        #     package A is
        #         new B ();
        if line.startswith("new"):
            indent -= 3

    return result


class Local_Var(object):
    __slots__ = ["name", "type", "default", "aliased", "constant", "address"]

    def __init__(
        self,
        name: str,
        type: str | CType,
        default: str = "",
        aliased: bool = False,
        constant: bool = False,
        address: str = "",
    ):
        self.set_type(type)
        self.name = name
        self.default = default
        self.aliased = aliased
        self.constant = constant
        # Imported views of borrowed C storage must not be initialized or
        # finalized by Ada. The expression supplies their address.
        self.address = address

    def __repr__(self):
        return "<Local_Var name=%s type=%s>" % (self.name, self.type)

    def set_type(self, type: str | CType):
        """self.type (unlike the `type` param here) is always a CType: a
        bare Ada type name string gets wrapped in an AdaType.
        """
        if isinstance(type, str):
            self.type = AdaType(type)
        else:
            self.type = type

    def force_default(self):
        """Variable should have a default value, for return value for example.
        Set default from the type if self.default is not set.
        """
        if self.default == "" and isinstance(self.type, AdaType):
            self.default = self.type.get_default()

    def _type(self, lang: str, pkg: Package) -> str:
        """`pkg` is the package in which we insert the variable, and is used
        to add necessary with statements, if any.
        """
        if lang == "ada":
            return self.type.as_ada_param(pkg)
        elif lang == "ada->c":
            return self.type.as_c_param(pkg)
        elif lang == "c->ada":
            converted = self.type.convert_from_c()
            return converted.c_type if converted else ""

    def spec(
        self,
        pkg: Package,
        length: int = 0,
        lang: str = "ada",
        show_default: bool = True,
    ) -> str:
        """Format the declaration for the variable or parameter.
        'length' is the minimum length that the name should occupy (for
        proper alignment when there are several variables.
        """
        t = self._type(lang=lang, pkg=pkg)
        aliased = ""
        if self.aliased:
            aliased = "aliased "

        if self.address:
            assert not self.default
            return "%-*s : %s%s%s with Import, Address => %s" % (
                length,
                self.name,
                "constant " if self.constant else "",
                aliased,
                t,
                self.address,
            )

        if self.default and show_default:
            return "%-*s : %s%s%s := %s" % (
                length,
                self.name,
                "constant " if self.constant else "",
                aliased,
                t,
                self.default,
            )
        else:
            return "%-*s : %s%s" % (length, self.name, aliased, t)

    def as_call(
        self, pkg: Package, lang: str = "ada", value: Optional[str] = None
    ) -> CodeCall:
        """Pass self (or the value) as a parameter to an Ada subprogram call,
        implemented in the given language. See comments at the beginning
        of this package for valid values of LANG.
        'pkg' is the instance of Package in which the call occurs.
        :return: an instance of CodeCall
        """
        n = value or self.name
        if isinstance(self.type, CType):
            return self.type.as_call(
                name=n, pkg=pkg, lang=lang, wrapper="%s", is_temporary_variable=True
            )
        else:
            return CodeCall(call=n, precall=[], postcall=[], tmpvars=[])


class Parameter(Local_Var):
    __slots__ = [
        "name",
        "type",
        "default",
        "aliased",
        "mode",
        "doc",
        "ada_binding",
        "for_function",
        "is_temporary_variable",
        "c_mode",
        "ownership",
        "is_caller_allocates",
        "classwide"
    ]

    def __init__(
        self,
        name: str,
        type: str | CType,
        default: str = "",
        doc: str = "",
        mode: str = "in",
        for_function: bool = False,
        ada_binding: bool = True,
        is_temporary_variable: bool = False,
        c_mode: str = "in",
        ownership: str | bool = "none",
        is_caller_allocates: bool = False,
        classwide: bool = False,
    ):
        """
        'mode' is the mode for the Ada subprogram, and is automatically
           converted when generating a subprogram as a direct C import.

        :param for_function: whether the parameter belongs to a procedure
           or a function.

        :param ada_binding: if False, the parameter will not be displayed
           in the profile of Ada subprograms (although, of course, it will
           be passed to the C subprograms)

        :param is_temporary_variable: True if this parameter represents a
           local variable. In this case, we can sometimes avoid creating
           other such variables, a minor optimization.

        :param 'c_mode' is the original mode of parameter in C

        :param 'ownership' means that caller should free memory if 'full'

        :param is_caller_allocates: True if memory for the parameter should
           be allocated by method caller
        """
        assert mode in ("in", "out", "in out", "not null access", "access"), (
            "Incorrect mode: %s" % mode
        )

        super(Parameter, self).__init__(name, type, default=default)
        self.mode = mode
        self.doc = doc
        self.ada_binding = ada_binding
        self.for_function = for_function
        self.is_temporary_variable = is_temporary_variable
        self.c_mode = c_mode
        self.ownership = ownership
        self.is_caller_allocates = is_caller_allocates
        self.classwide = classwide

    def _type(self, lang: str, pkg: Package) -> str:
        mode = self.mode

        if lang == "ada->c" and mode != "in" and self.for_function:
            mode = "access"

        if mode in ("in out", "out") and hasattr(self.type, "userecord"):
            userec = self.type.userecord
            self.type.userecord = False
            t = super(Parameter, self)._type(lang=lang, pkg=pkg)
            self.type.userecord = userec
        else:
            t = super(Parameter, self)._type(lang=lang, pkg=pkg)

        if self.classwide:
            t = t + "'Class"

        if mode != "in":
            return "%s %s" % (mode, t)
        return t

    def as_call(
        self, pkg: Package, lang: str = "ada", value: Optional[str] = None
    ) -> CodeCall:
        """'pkg' is the package instance in which the call occurs."""

        assert lang in ("ada", "c->ada", "ada->c")

        if not self.ada_binding:
            if self.default is not None:
                return CodeCall(
                    call=self.default, precall=[], postcall=[], tmpvars=[]
                )
            else:
                return CodeCall(
                    call="Parameter not bound in Ada",
                    precall=[],
                    postcall=[],
                    tmpvars=[],
                )
        else:
            wrapper = "%s"
            n = value or self.name

            # We know that for a C function, an "in out" parameter is
            # implemented as an "access parameter", so we'll need to take a
            # 'Access. In the call to as_call() below, though, we still pass
            # the original mode ("in out") not "access", so that as_call()
            # knows whether we need to make a copy of the parameter or not.
            # An "access" parameter is a pointer already: it is passed as it
            # is, and only a conversion temporary needs a 'Access, which
            # as_call() adds itself.

            if (
                lang == "ada->c"
                and self.mode not in ("in", "access")
                and self.for_function
            ):
                wrapper = "%s'Access"

            if isinstance(self.type, CType):
                call = self.type.as_call(
                    name=n,
                    pkg=pkg,
                    lang=lang,
                    mode=self.mode,
                    wrapper=wrapper,
                    is_temporary_variable=self.is_temporary_variable,
                )
                if (
                    (self.ownership == "full" or self.ownership == True)
                    and lang == "ada->c"
                ):
                    if isinstance (self.type, Fundamental):
                        if self.type.as_ada_param(pkg)[-7] == "_Record":
                            call = call._replace(precall=["--  transfer-ownership='full'\nAdjust (%s);" % n])
                        else:
                            call = call._replace(precall=["if %s /= null then\n--  transfer-ownership='full'\nAdjust (%s.all); end if;" % (n, n)])
                    elif isinstance (self.type, UTF8) and call.freecall:
                        # C takes ownership of the string we allocated for it,
                        # and frees it itself later on. Freeing it here would
                        # leave C with a dangling pointer.
                        call = call._replace(freecall=[])

                return call
            else:
                return CodeCall(call=n, precall=[], postcall=[], tmpvars=[])

    def direct_c_map(self) -> bool:
        """Whether the parameter can be passed as is to C"""
        return self.type.direct_c_map()

    def value(self) -> str | bool:
        if not self.ada_binding:
            if self.default is not None:
                return self.default
            else:
                return "Parameter not bound in Ada"
        else:
            return self.ada_binding

    def get_doc(self):
        if (
            (self.ownership == "full" or self.ownership == True)
            and self.type.print_ownership_comment()
        ):
            if (
                (isinstance (self.doc, str) and self.doc == "")
                or (isinstance (self.doc, list) and len(self.doc) == 0)
            ):
                return ("@param %s has transfer-ownership='full'. " % self.name)
            else:
                doc = self.doc
                if not doc.endswith("."):
                    doc = doc + "."
                return doc + " Has transfer-ownership='full'."
        else:
            return self.doc


def base_name(qname) -> str:
    """Return the basename for a fully qualified name:
    Pkg.Name  => Name
    """
    if "." in qname:
        return qname[qname.rfind(".") + 1 :]
    else:
        return qname


def package_name(qname) -> str:
    """Return the package part of a fully qualified name:
    Pkg.Child.Name  => Pkg.Child
    Name      => ""
    """
    if "." in qname:
        index = qname.rfind(".")
        if qname[index - 1] != ".":  # ignore ".." in ranges
            return qname[:index]
    return ""


max_profile_length = 79 - len(" is")


class Subprogram(object):
    """An Ada subprogram that we are generating"""

    def __init__(
        self,
        name: str,
        code: list[str] = [],
        plist: list[Parameter] = [],
        local_vars: list[Local_Var] = [],
        returns: Optional[CType] = None,
        doc: str | list[str] = [],
        showdoc: bool = True,
        convention: Optional[str] = None,
        lang: str = "ada",
        allow_none: bool = True,
        no_spec: bool = False,
        overriding: bool = False,
        indent: int = 3,
        catch_exception: bool = False,
    ):
        """Create a new subprogram.
        'plist' is a list of Parameter.
        'local_vars' is a list of Local_Var.
        'doc' is a string or a list of paragraphs.
        'code' is a list of Ada code fragments (joined here into the
            subprogram's body); the empty list means no body is output.
        'lang' is the language for the types of parameters (see comment at
            the top of this file).
        'allow_none': when this is an anonymous subprogram (and therefore
            used for a callback), this indicates whether the callback can be
            null or not).
        'no_spec': do not generate spec if True
        'overriding': add `overriding` keyword to spec/body
        The code will be automatically pretty-printed, and the appropriate
        pragma Unreferenced are also added automatically.
        """
        assert returns is None or isinstance(returns, CType)
        assert lang in ("ada", "c->ada", "ada->c")

        self.name = name
        self.plist = plist
        self.returns = returns
        self.local = local_vars
        self.showdoc = showdoc
        self.convention = convention  # "lang"
        self.allow_none = allow_none
        self._import = None
        self._nested = []  # nested subprograms
        self._deprecated = (False, "")  # True if deprecated
        self._manual_body = None  # Written by user explicitly
        self.no_spec = no_spec
        self.overriding = overriding
        self.indent = indent
        self.catch_exception = catch_exception

        self.lang = lang  # Language for the types of parameters

        # Stitched here (rather than by every caller) since nothing else
        # ever composes multiple Subprograms' code together at the list
        # level -- unlike CodeCall's precall/postcall/freecall, this is a
        # terminal use of the fragments.
        joined: str = "".join(code)
        if joined and not joined.endswith(';'):
            self.code = joined + ";"
        else:
            self.code = joined

        if isinstance(doc, list):
            self.doc = doc
        else:
            self.doc = [doc]

    def import_c(self, cname):
        """Declares that 'self' is implemented as a pragma Import.
        This returns 'self' so that it can be chained:
           s = Subprogram(...).import_c('...')
        """
        self._import = 'pragma Import (C, %s, "%s");' % (self.name, cname)
        return self

    def mark_deprecated(self, msg):
        """Mark the subprogram as deprecated"""

        self._deprecated = (True, msg)

    def add_nested(self, *args):
        """Add some nested subprograms"""
        for subp in args:
            self._nested.append(subp)
        return self

    def set_body(self, body):
        """Overrides the body of the subprogram (after "is")"""
        self._manual_body = body

    def profile(
        self, pkg, indent="   ", maxlen=max_profile_length, as_type=False, specs=False
    ) -> str:
        """Compute the profile for the subprogram"""

        returns = self.returns and self.returns.as_return(pkg=pkg)

        if returns:
            prefix = "function"
            if self.lang == "ada->c":
                suffix = " return %s" % returns.c_type
            elif self.lang == "c->ada":
                suffix = " return %s" % returns.c_type
            else:
                if isinstance (self.returns, Record) and self.returns.is_ptr:
                    suffix = " return %s" % returns[1]
                else:
                    suffix = " return %s" % returns.ada_type
        else:
            prefix = "procedure"
            suffix = ""

        if self.overriding:
            prefix = "overriding " + prefix

        if (not as_type) and self.name:
            prefix = indent + prefix + " " + base_name(self.name)
        elif self.allow_none:
            prefix = "access %s" % prefix
        else:
            prefix = "not null access %s" % prefix

        if self.plist:
            # First test: all parameters on same line
            plist = [p.spec(pkg=pkg, lang=self.lang) for p in self.plist]
            p = " (" + "; ".join(plist) + ")"

            # If too long, split on several lines
            if len(p) + len(prefix) + len(suffix) > maxlen:
                max = max_length([p_iter.name for p_iter in self.plist])
                plist = [
                    p_iter.spec(
                        pkg=pkg,
                        length=max,
                        lang=self.lang,
                        show_default=self.lang == "ada",
                    )
                    for p_iter in self.plist
                ]
                p = "\n   " + indent + "(" + (";\n    " + indent).join(plist) + ")"

        else:
            p = ""

        # Should the "return" go on a separate line ?
        if p and suffix and len(p.splitlines()[-1]) + len(suffix) > maxlen:
            return prefix + p + "\n   " + indent + suffix
        else:
            return prefix + p + suffix

    def add_withs_for_subprogram(self, pkg, in_specs):
        """
        Add required withs to the package (either in specs or body).

        The lang determines how the profile is rendered (see ``profile``
        and ``Parameter._type``), which in turn dictates which withs are
        actually needed:

        * ``lang == "ada"`` -> profile uses the Ada-side type
          (``r[0]`` / ``as_ada_param``); we need a with for the package
          containing that type. This is what the ``else`` branch does
          below for the return type; parameters use ``add_with`` on the
          type, which adds the Ada-side package too.
        * ``lang in ("ada->c", "c->ada")`` -> profile uses the C-side
          type (``cparam``, e.g. ``System.Address`` for a GObject, but
          potentially a qualified name like
          ``Gtkada.Bindings.chars_ptr_array_access`` for a TOML-overridden
          ``AdaType``). The Ada-side package is *not* what the rendered
          spec references, so calling the generic ``add_with`` here would
          produce a spurious -- potentially circular -- dependency (see
          the GtkAccessibleHypertext / GtkAccessibleHyperlink case).
          Instead we add a with for the *cparam* package (skipped for
          ``System``, which is implicit in Ada) and let
          ``convert_from_c_add_with`` pull in any extra withs that the
          C-side rendering itself needs (e.g. ``Gtkada.Types`` for the
          ``UTF8`` ``Chars_Ptr``).
        """
        if self.returns:
            r = self.returns.as_return(pkg=pkg)
            if self.lang in ("ada->c", "c->ada"):
                pkg.add_with(package_name(r.c_type), specs=in_specs)
                self.returns.convert_from_c_add_with(pkg=pkg, specs=in_specs)
            else:
                pkg.add_with(package_name(r.ada_type), specs=in_specs)

        if self.plist:
            for p in self.plist:
                if self.lang in ("ada->c", "c->ada"):
                    # Same reasoning as for the return type above: the
                    # parameter is rendered as its cparam (via
                    # ``Parameter._type``), so we only need a with for
                    # the cparam's package, not the Ada-side one.
                    pkg.add_with(package_name(p.type.cparam), specs=in_specs)
                    p.type.convert_from_c_add_with(pkg=pkg, specs=in_specs)
                else:
                    p.type.add_with(pkg=pkg, specs=in_specs)

    def formatted_doc(self, indent="   ") -> str:
        if self.showdoc:
            doc = []
            lastparam = []
            returns = []

            for d in self.doc:
                if isinstance(d, str) and d.lstrip().startswith("@return "):
                    returns.append(d)
                elif isinstance(d, str) and d.lstrip().startswith("@lastparam "):
                    lastparam.append("@param" + d.replace("@lastparam", ""))
                else:
                    doc.append(d)

            if self._deprecated[0]:
                doc += [self._deprecated[1]]
            if self.lang == "ada":
                doc += [p.get_doc() for p in self.plist]
            else:
                doc += [p.doc for p in self.plist]

            doc += lastparam

            if self.returns:
                doc += returns
        else:
            doc = []

        return format_doc(doc, indent=indent, separate_paragraphs=False)

    def spec(
        self, pkg, indent="   ", show_doc=True, maxlen=max_profile_length, as_type=False
    ) -> str:
        """Return the spec of the subprogram"""

        if self.no_spec:
            return ""

        result = (
            self.profile(pkg=pkg, indent=indent, maxlen=maxlen, as_type=as_type) + ";"
        )

        if self._import:
            result += "\n" + indent + self._import

        if self._deprecated[0]:
            result += "\n" + indent + "pragma Obsolescent (%s);" % self.name

        if self.convention:
            result += (
                "\n"
                + indent
                + "pragma Convention (%s, %s);" % (self.convention, self.name)
            )

        if show_doc:
            doc = self.formatted_doc(indent=indent)
        else:
            doc = ""

        return result + doc

    def _find_unreferenced(self, local_vars="", indent="   ") -> str:
        """List the pragma Unreferenced statements that are needed for this
        subprogram.
        """
        unreferenced = []
        for p in self.plist:
            if not re.search(r"\b%s\b" % p.name, self.code + local_vars, re.IGNORECASE):
                unreferenced.append(p.name)

        if unreferenced:
            return indent + "   pragma Unreferenced (%s);\n" % (", ".join(unreferenced))
        else:
            return ""

    def _format_local_vars(self, pkg, indent="   ") -> str:
        """The list of local variable declarations"""
        if self.local:
            max = max_length([p.name for p in self.local])
            result = []
            seen = set()

            for v in self.local:
                if v.name not in seen:
                    seen.add(v.name)
                    result.append(v.spec(pkg=pkg, length=max))

            return indent + "   " + (";\n   " + indent).join(result) + ";\n"
        else:
            return ""

    def body(self, pkg, indent="   ") -> str:
        if not self.code and not self._manual_body:
            return ""

        result = box(base_name(self.name), indent=indent) + "\n\n"
        profile = self.profile(pkg=pkg, indent=indent)
        result += profile

        if profile.find("\n") != -1:
            result += "\n" + indent + "is\n"
        else:
            result += " is\n"

        local = self._format_local_vars(pkg=pkg, indent=indent)
        auto = self._find_unreferenced(local_vars=local, indent=indent)

        for s in self._nested:
            auto += s.spec(pkg=pkg, indent=indent + "   ") + "\n"
            auto += s.body(pkg=pkg, indent=indent + "   ")

        auto += local
        auto += indent + "begin\n"
        auto += indent_code(self.code, indent=len(indent) + self.indent)

        if self._manual_body:
            result += indent + self._manual_body % {"auto": auto}
        else:
            result += auto

        if self.catch_exception:
            result += indent + "exception when E : others => Process_Exception (E);\n"
        return result + indent + "end %s;\n" % base_name(self.name)

    def call(self, in_pkg=None, extra_postcall="", values=dict(), lang=None, extra_precall="") -> CodeCall:
        """A call to 'self'.
        The parameters that are passed to self are assumed to have the
        same name as in self's declaration. When 'self' is implemented
        as a pragma Import, proper conversions are done.
        'in_pkg' is used to fully qualify the name of the subprogram, to
        avoid ambiguities. This is optional. This is an instance of Package.

        Returned value is a tuple:
            ("code", "variable_for_return", tmpvars=[])
        where "code" is the code to execute for the call, including
        creation of temporary variables, and "variable_for_return" is
        either None, or the code to get the result of the subprogram.
        So a call is:
            declare
               tmp_vars;
            begin
               code;
               extra_postcall;
               return variable_for_return;  --  Omitted for procedures
            end;

        See comments at the beginning of this package for valid LANG values.
        """

        assert in_pkg is not None
        assert isinstance(in_pkg, Package)

        if lang:
            pass
        elif self._import:
            lang = "ada->c"
        else:
            lang = "ada"

        assert lang in ("ada", "c->ada", "ada->c")

        tmpvars  = []
        precall  = [extra_precall] if extra_precall else []
        params   = []
        freecall = []
        postcall = [extra_postcall] if extra_postcall else []

        for arg in self.plist:
            c = arg.as_call(
                pkg=in_pkg,
                lang=lang,  # An instance of CodeCall
                value=values.get(arg.name.lower(), None),
            )
            params.append(c.call)
            tmpvars.extend(c.tmpvars)
            precall.extend(c.precall)
            # Matches the historical string-concatenation order
            # (postcall = c.postcall + postcall): each arg's postcall is
            # prepended, so the last-processed arg's cleanup/postcall runs
            # first -- some bindings rely on this ordering (e.g. a later
            # out-param's postcall writing a value that an earlier
            # out-param's postcall reads).
            postcall = c.postcall + postcall
            freecall = c.freecall + freecall

        if params:
            call = "%s (%s)" % (self.name, ", ".join(params))
        else:
            call = self.name

        returns = self.returns and self.returns.as_return(pkg=in_pkg)
        if returns is not None:
            if lang == "ada->c":
                self.returns.convert_from_c_add_with(pkg=in_pkg)

                tmpvars.extend(returns.tmp_vars)
                if "%(tmp)s" in returns.conversion:
                    # Result of Internal is used to create a temp. variable,
                    # which is then returned. This variable has the same type
                    # as the Ada type (not necessarily same as Internal)
                    call = returns.conversion % {"var": call, "tmp": "Tmp_Return"}

                    tmpvars.append(Local_Var("Tmp_Return", returns.ada_type))
                    result = CodeCall(
                        call=call,
                        precall=precall,
                        postcall=postcall,
                        freecall=freecall,
                        returnvar="Tmp_Return",
                        tmpvars=tmpvars,
                    )

                elif postcall or freecall:
                    tmpvars.append(Local_Var("Tmp_Return", returns.c_type))
                    call = "Tmp_Return := %s" % call
                    result = CodeCall(
                        call=call,
                        precall=precall,
                        postcall=postcall,
                        freecall=freecall,
                        returnvar=returns.conversion % {"var": "Tmp_Return"},
                        tmpvars=tmpvars,
                    )

                else:
                    # No need for a temporary variable
                    result = CodeCall(
                        call=None,
                        precall=precall,
                        postcall=postcall,
                        freecall=freecall,
                        returnvar=returns.conversion % {"var": call},
                        tmpvars=tmpvars,
                    )

            else:  # "ada" or "c->ada"
                if postcall or freecall:
                    # We need to use a temporary variable, since there are
                    # cleanups to perform. This will not work if the function
                    # returns an unconstrained array though.
                    tmpvars.append(Local_Var("Tmp_Return", returns.ada_type))
                    call = "Tmp_Return := %s" % call
                    result = CodeCall(
                        call=call,
                        precall=precall,
                        postcall=postcall,
                        freecall=freecall,
                        returnvar="Tmp_Return",
                        tmpvars=tmpvars,
                    )
                else:
                    # No need for a temporary variable
                    result = CodeCall(
                        call=None,
                        precall=precall,
                        postcall=postcall,
                        freecall=freecall,
                        returnvar=call,
                        tmpvars=tmpvars,
                    )

        else:
            # A procedure
            result = CodeCall(
                call=call,
                precall=precall,
                postcall=postcall,
                freecall=freecall,
                returnvar=None,
                tmpvars=tmpvars,
            )

        return result

    def freecall(self, in_pkg=None, values=dict()) -> str:
        """Returns code (string) thet frees temporary parameters
        """
        if self._import:
            lang = "ada->c"
        else:
            lang = "ada"

        freecall = []

        for arg in self.plist:
            c = arg.as_call(
                pkg=in_pkg,
                lang=lang,  # An instance of CodeCall
                value=values.get(arg.name.lower(), None),
            )
            # Matches the historical prepend order (see call()).
            freecall = c.freecall + freecall
        return "".join(freecall)

    def call_to_string(self, call: CodeCall, lang="ada") -> str:
        """CALL is the result of call() above.
        This function returns a string that contains the code for the
        subprogram.
        """
        result = call.code()
        ada_retval = call.returnvar
        if ada_retval:
            if lang == "c->ada":
                # Add code to convert ada_retval back to C (this
                # is the returned value from a callback, for instance)
                # This code block is already semicolon-terminated
                return_val = self.returns.convert_to_c() % {"var": ada_retval}
            else:
                # ada_retval is just an identifier so we need to add a semicolon
                return_val = ada_retval + ';'
            result += f"return {return_val}"
        return result


class Code(object):
    """
    Some text to insert in a package.  This can be either some code, or the
    comments for the code. In the latter case, the comment will be
    automatically formatted (and C names substituted as appropriate).
    """

    def __init__(self, content: str, iscomment: bool = False, fill: bool = True, format = True):
        """:param:`fill` whether to reflow the text if this is a comment.
        :param:`add_newline` whether the block should have a leading newline
        """
        self.content = content
        self.iscomment = iscomment
        self.fill = fill
        self.add_newline = True
        self.do_format = format

    def format(self, indent="") -> str:
        """Return the code that should be written into a package"""
        if self.iscomment:
            return format_doc(self.content, indent=indent, fill=self.fill)
        else:
            if self.do_format:
                return indent_code(self.content, indent=len(indent), addnewlines=False)
            else:
                return self.content


class Section(object):
    """A group of types and subprograms in an Ada package.
    There is a single section with a given name in the package
    """

    group_getters_and_setters = False
    # If true, a getter will be displayed with its corresponding setter.
    # Only one doc will be displayed for the two, and no separation line
    # will be output.

    sort_alphabetically = False
    # If true, subprograms are all sorted alphabetically, otherwise the
    # order is alphabetical for getters, but setters appear just after the
    # getter.

    def __init__(self, pkg: Package, name: str):
        self.pkg = pkg  # The instance of Package in which the section is
        self.name = name
        self.__comment = ""
        self.__objects = []  # List of objects. These are tuples:
        #    (Code or Subprogram or Package instance,
        #     in_spec)

        # Whether we should sort the objects. If yes, code always comes before
        # subprograms. Otherwise, they are output in the order they were added
        self.sort_objects = (
            not Section.sort_alphabetically or Section.group_getters_and_setters
        )

    def add_comment(self, comment, fill=True):
        """If 'fill' is true, the comment is automatically split on several
        lines if needed. Otherwise, the comment is assumed to be already
        formatted properly, minus the leading --
        """
        if comment == "":
            self.__comment += "   --\n"
        else:
            self.__comment += (
                "".join(format_doc(comment, indent="   ", fill=fill)) + "\n"
            )

    def add(self, obj, in_spec=True, add_newline=True, format = True):
        """Add one or more objects to the section (subprogram, code,...).
        :param:`add_newline` indicates whether the object should be
        followed by a blank line. There is never a blank line between some
        code and the following comment.
        """

        iscode = False

        if isinstance(obj, bytes) or isinstance(obj, str):
            obj = Code(obj, format=format)
            iscode = True
        elif isinstance(obj, Package):
            obj.isnested = True

        obj.add_newline = add_newline

        if iscode:
            #  Take care of duplicated entries. May happen in case of
            #  subpackages in GIR files
            for o, s in self.__objects:
                if s == in_spec and isinstance(o, Code):
                    if o.content == obj.content:
                        return False
        self.__objects.append((obj, in_spec))

        return True

    def _group_objects(self):
        """Returns a list of subprograms for the specs. In each nested list,
        the subprograms are grouped and a single documentation is output for
        the whole group. At the same time, this preserves the order of
        groups, so they appear in the order in which the first subprogram
        in the group appeared.
        """

        if self.sort_objects:
            code = []
            subprograms = []
            tmp = dict()  # group_name => [subprograms]

            gtk_new_index = 0

            for obj, in_spec in self.__objects:
                if not in_spec:
                    continue

                if isinstance(obj, Code) or isinstance(obj, str):
                    code.append([obj])

                elif isinstance(obj, Subprogram) or isinstance(obj, Package):
                    b = base_name(obj.name)
                    name = (
                        b.replace("Get_", "")
                        .replace("Query_", "")
                        .replace("Gtk_New", "")
                        .replace("Gdk_New", "")
                        .replace("Initialize", "")
                        .replace("Set_From_", "")
                        .replace("Set_", "")
                    )

                    if b in ("Gtk_New", "Gdk_New", "G_New"):
                        # Always create a new group for Gtk_New, since they all
                        # have different parameters. But we still want to group
                        # Gtk_New and Initialize.
                        t = tmp["Gtk_New%d" % gtk_new_index] = [obj]
                        subprograms.append(t)
                    elif b == "Initialize":
                        tmp["Gtk_New%d" % gtk_new_index].append(obj)
                        gtk_new_index += 1
                    elif name in tmp:
                        tmp[name].append(obj)  # Also modified in result
                    else:
                        tmp[name] = [obj]
                        subprograms.append(tmp[name])

                else:
                    print("Unexpected contents in package %s\n" % (type(obj),))

            return code + subprograms

        else:
            return [[obj] for obj, in_spec in self.__objects if in_spec]

    def spec(self, pkg, indent) -> str:
        """Return the spec of the section"""

        result = ""
        add_newline = False

        for group in self._group_objects():
            for obj in group:
                # If the previous object requested a trailing newline, and the
                # current object is not a comment, then add the newline now.
                if add_newline and (not isinstance(obj, Code) or not obj.iscomment):

                    result += "\n"

                if isinstance(obj, Code):
                    result += obj.format(indent=indent).strip("\n") + "\n"
                    add_newline = obj.add_newline

                elif isinstance(obj, Subprogram):
                    show_doc = (
                        not Section.group_getters_and_setters
                        and not obj.name.startswith("Gtk_New")
                    ) or obj == group[-1]
                    result += (
                        obj.spec(pkg=pkg, show_doc=show_doc, indent=indent).strip("\n")
                        + "\n"
                    )
                    add_newline = (
                        hasattr(obj, "add_newline") and obj.add_newline and show_doc
                    )

                elif isinstance(obj, Package):
                    result += obj.spec().strip("\n") + "\n"
                    add_newline = hasattr(obj, "add_newline") and obj.add_newline

                elif isinstance(obj, str):
                    print(
                        "Not adding unicode to package: %s\n" % (obj.encode("UTF-8"),)
                    )

        if add_newline:
            result += "\n"

        if result:
            if self.__comment:
                result = self.__comment + "\n" + result
            elif self.name:
                result = "\n" + result
            if self.name:
                result = box(self.name) + "\n" + result

        return result

    def body(self, pkg, indent) -> str:
        result = []

        for obj, in_spec in self.__objects:
            if in_spec or not isinstance(obj, Code):
                continue
            result.append(obj.format(indent=indent))  # ignores obj.add_newline

        body_subprograms = [
            (obj, in_spec)
            for obj, in_spec in self.__objects
            if not isinstance(obj, Code)
        ]
        body_subprograms.sort(key=lambda x: base_name(x[0].name))

        # First output for the subprograms only defined in the body

        for obj, in_spec in body_subprograms:
            if not in_spec:
                if isinstance(obj, Subprogram):
                    result.append(obj.spec(pkg=pkg, indent=indent))
                else:
                    result.append(obj.spec())
                result.append("")

        # Then output all the bodiesx

        for obj, in_spec in body_subprograms:
            if isinstance(obj, Subprogram):
                b = obj.body(pkg=pkg, indent=indent)
            else:
                b = obj.body() + "\n"
            if b:
                result.append(b)

        return "\n".join(result)


class Package(object):
    copyright_header = ""
    # Can be overridden by applications to change the copyright header

    def __init__(
        self,
        name: str,
        doc: list[str] = [],
        isnested: bool = False,
        original_name: str = "",
    ):
        """'doc' is a list of strings, where each string is a paragraph"""
        self.name = name
        self.doc = doc
        self.original_name = original_name

        self.sections = []  # [Section]
        self.spec_withs = dict()  # "pkg" -> use, might_be_unused, limited:Boolean
        self.body_withs = dict()  # "pkg" -> use, might_be_unused, limited:Boolean
        self.use_types  = set()
        self.private = []  # Private section
        self.language_version = ""  # a pragma to be put just after the headers
        self.formal_params = ""  # generic formal parameters
        self.elaborate_body = False
        self.isnested = isnested
        self.pkg_body = None

    def __repr__(self) -> str:
        return "<Package %s>" % self.name

    def section(self, name: str) -> Section:
        """Return an existing section (or create a new one) with the given
        name.
        """
        for s in self.sections:
            if s.name == name:
                return s

        s = Section(self, name)
        self.sections.append(s)
        return s

    def pkg_body_section(self) -> Section:
        """Return an existing section (or create a new one) for package code.
        """
        if self.pkg_body is None:
            self.pkg_body = Section(self, "package body")
        return self.pkg_body

    def add_with(
        self,
        pkg: str | list[str],
        specs: bool = True,
        do_use: bool = True,
        might_be_unused: bool = False,
        limited=False,
    ):
        """Add a with+use clause for pkg, where pkg can also be a list.
        Automatic casing is performed. If specs is True, the withs are
        added to the specs of the package, otherwise to the body.

        :param:`might_be_unused` True if the package might not be used and
           requires a pragma Warnings Off.
        """
        if pkg == "":
            return
        # The hand-written Glib bindings inject System types implicitly via
        # type renamings; for those packages "with System" is redundant and
        # would only add noise. But explicit `[[extra.with_spec]] pkg =
        # "System"` from a TOML must be honoured — packages that expose
        # System.Address in their spec need it.
        if type(pkg) == str:
            if pkg == "System" and do_use:
                return

            if pkg.startswith("access constant "):
                pkg = pkg.removeprefix("access constant ")
            elif pkg.startswith("access "):
                pkg = pkg.removeprefix("access ")

        if type(pkg) == str:
            pkg = [pkg]

        l_name = self.name.lower().split(".")
        for p in pkg:

            def sublist(sub, parent):
                """return a non-empty list if sub is not a sublist of parent"""
                return [elem for elem in sub if elem not in parent]

            l_p_name = p.lower().split(".")
            if not sublist(l_p_name, l_name):
                continue  # Already imported by construction

            # Merge with the flags already recorded for p in the very
            # dictionary we are about to write to: a body with must not
            # inherit `limited` from its spec counterpart, or the full view
            # it was asked for would be lost.
            target = self.spec_withs if specs else self.body_withs

            # Need to unpack the tuple to use values in a bool clause
            # as a tuple always evaluates to True
            prev_do_use, prev_might_be_unused, prev_limited = target.get(
                p, (False, False, False)
            )
            p_info = (
                do_use or prev_do_use,
                might_be_unused or prev_might_be_unused,
                limited or prev_limited
            )

            if specs:
                self.spec_withs[p] = p_info
                if not p_info[2]:
                    # A full with in the spec makes the one in the body
                    # redundant. A limited with does not: it only provides
                    # an incomplete view of the type, so a body that
                    # dereferences it still needs its own full with.
                    self.body_withs.pop(p, None)
            else:
                spec_info = self.spec_withs.get(p)
                if spec_info is None or spec_info[2]:
                    self.body_withs[p] = p_info

    def add_use_type(self, full_typename:str):
        """
        Add a top-level "use type [type]" clause to package body.
        [full_typename] must be fully namespaced.
        """
        if full_typename not in self.use_types:
            self.use_types.add(full_typename)

    def add_private(self, code: str, at_end: bool = False):
        if at_end:
            self.private.append(code)
        else:
            self.private.insert(0, code)

    def _output_withs(self, withs: dict[str, tuple[bool, bool]]) -> str:
        if withs:
            result = []
            m = max_length(withs)
            had_warnings_off = False

            # sort so that all packages for which 'might_be_unused' is True
            # are last in the list

            for w in sorted(
                list(withs.keys()), key=lambda w: "zz%s" % w if withs[w][1] else w
            ):
                do_use, might_be_unused, limited = withs[w]

                if might_be_unused and not had_warnings_off:
                    result.append("pragma Warnings(Off);  --  might be unused")
                    had_warnings_off = True

                if limited:
                    result.append("limited with %s;" % w)
                elif do_use:
                    result.append("with %-*s use %s;" % (m + 1, w + ";", w))
                else:
                    result.append("with %s;" % w)

            if had_warnings_off:
                result.append("pragma Warnings(On);")

            return "\n".join(result) + "\n"
        return ""

    def _output_use_types(self) -> str:
        """Return string of use type clauses to insert into package spec or body"""
        if not self.use_types:
            return ""
        result = []
        for typ in sorted(self.use_types):
            result.append (f"use type {typ};")
        return "\n" + "\n".join(result) + "\n"

    def section_order(self, name: str) -> int:
        """Return a numerical order for sections"""
        order = {
            "": 0,
            "Callbacks": 1,
            "Enumeration Properties": 2,
            # Primitive operations first
            "Constructors": 3,
            "Methods": 4,
            "GtkAda additions": 5,
            "Inherited subprograms (from interfaces)": 6,
            # Then non-primitive (so that we can freeze the type, for
            # instance by instantiating lists)
            "Functions": 8,
            "Lists": 9,
            # General data independent of the type
            "Properties": 10,
            "Signals": 11,
            # Instantiating new generic packages freezes the types, so
            # should be last
            "Interfaces": 12,
        }
        return order.get(name, 1000)

    def spec(self) -> str:
        """Returns the spec of the package, in the file `out`"""

        result = []

        if not self.isnested:
            indent = ""
            if Package.copyright_header:
                result.append(Package.copyright_header)

            if self.language_version:
                result.append(self.language_version)

            if self.doc:
                result.append(format_doc(self.doc, indent=""))
            else:
                result.append(
                    "--  Binding to the %s class"
                    % (self.original_name or self.name.split(".")[-1])
                )

            result.append("")
            result.append('pragma Warnings (Off, "*is already use-visible*");')
            result.append(self._output_withs(self.spec_withs))

        else:
            indent = "   "

        if self.formal_params:
            result.append(indent + "generic")
            result.append(indent + "   %s" % self.formal_params)
        result.append(indent + "package %s is\n" % self.name)

        if self.elaborate_body:
            result.append(indent + "   pragma Elaborate_Body;\n")

        self.sections.sort(key=lambda x: (self.section_order(x.name)))

        for s in self.sections:
            sec = s.spec(pkg=self, indent=indent + "   ")
            if sec:
                result.append(sec.strip("\n") + "\n")

        if self.private:
            result.append(indent + "private")
            result.extend(self.private)

        result.append(indent + "end %s;" % self.name)
        return "\n".join(result)

    def body(self) -> str:
        """Returns the body of the package"""

        result = []
        body = ""

        if self.isnested:
            indent = "   "
        else:
            indent = ""

        for s in self.sections:
            b = s.body(pkg=self, indent=indent + "   ")
            if b:
                body += "\n" + b

        if not body and not self.elaborate_body:
            return ""

        if not self.isnested:
            if Package.copyright_header:
                result.append(Package.copyright_header)

            if self.language_version:
                result.append(self.language_version)

            result.append("pragma Style_Checks (Off);")
            result.append('pragma Warnings (Off, "*is already use-visible*");')

            # Add these as one list item to avoid emitting empty newlines
            type_packages = [tname.rsplit('.', 1)[0] for tname in self.use_types]
            for tpkg in type_packages:
                if tpkg not in self.body_withs:
                    self.body_withs[tpkg] = False,False,False
            result.append(self._output_withs(self.body_withs) + self._output_use_types())

        result.append(indent + "package body %s is" % self.name)
        result.append(body)
        if self.pkg_body is not None:
            result.append (indent + "begin")
            result.append (self.pkg_body.body(pkg=self, indent=indent + "   "))
        result.append(indent + "end %s;" % self.name)
        return "\n".join(result)
