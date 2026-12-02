# Generate OMPT callback/trace emit stubs.
#
# Copyright (C) 2026 Free Software Foundation, Inc.
#
# This file is part of the GNU Offloading and Multi Processing Library
# (libgomp).
#
# Libgomp is free software; you can redistribute it and/or modify it
# under the terms of the GNU General Public License as published by
# the Free Software Foundation; either version 3, or (at your option)
# any later version.
#
# Libgomp is distributed in the hope that it will be useful, but WITHOUT ANY
# WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
# FOR A PARTICULAR PURPOSE.  See the GNU General Public License for
# more details.
#
# Under Section 7 of GPL version 3, you are granted additional
# permissions described in the GCC Runtime Library Exception, version
# 3.1, as published by the Free Software Foundation.
#
# You should have received a copy of the GNU General Public License and
# a copy of the GCC Runtime Library Exception along with this program;
# see the files COPYING3 and COPYING.RUNTIME respectively.  If not, see
# <http://www.gnu.org/licenses/>.

from jinja2 import Environment, FileSystemLoader, select_autoescape

import argparse
import dataclasses
import yaml
import json

import typing as T
import re


V = T.TypeVar("V")
K = T.TypeVar("K")


SelectorShape: T.TypeAlias = T.Literal["FLAG", "VALUE", "TARGET_DATA_OP"]
ALL_SELECTOR_SHAPES = T.cast(tuple[SelectorShape], T.get_args(SelectorShape))


@dataclasses.dataclass
class NamedValue:
    type: str
    """
    C++ type for this named value.
    """

    name: str
    """
    Name of the field/parameter.
    """

    value: T.Optional[str]
    """
    Defaults to ``$$``.

    The substring ``$$`` is replaced with the name of the source for the datum
    this named value is derived from.

    Must be ``None`` for the ``source`` itself.
    """

    def value_expr(self, source: T.Union["NamedValue", str]) -> str:
        """
        Like ``value``, except replacing ``$$`` with ``source``, or its name
        (if it is a ``NamedValue``).

        Useful for generating the actual value expression for this field.
        """
        if isinstance(source, NamedValue):
            source = source.name
        return (self.value or "$$").replace("$$", source)


@dataclasses.dataclass
class Datum:
    source: NamedValue
    """
    Source argument of this datum.
    """

    args: T.List[NamedValue]
    """
    Argument(s) given to the OMPT tool callback derived from this source.

    If unspecified, defaults to passing the source through directly in a single
    argument of the same name and type as the source.
    """

    fields: T.List[NamedValue]
    """
    Trace record field(s) derived from this source.

    If unspecified, defaults to passing the source through directly in a single
    field of the same name and type as the source.

    If ``has_trace_record`` for the ``CallbackData`` this datum belongs to is
    ``False``, then the default is an empty list, and any non-empty list is
    ill-formed.
    """

    selector: T.Optional[SelectorShape]
    """
    Shape of the type of this selector argument, if it is one.

    ``FLAG`` indicates that the values of the selector are bit-wise flags,
    such as for the ``target_map_flag`` OMPT type.

    ``VALUE`` indicates that the values of this selector are integer values
    ranging from 1 to ``N``, where ``N`` is less than or equal to 64, such as
    for the ``target`` OMPT type.

    ``TARGET_DATA_OP`` indicates that this value is ``ompt_target_data_op_t``,
    which is special in that it has a single bitwise flag
    (``implementation_specific``), and otherwise uses distinct values.

    If the value is ``None``, this argument is not a selector argument.

    There is at most one selector per callback.

    Defaults to ``None``.
    """

    assign_id: bool
    """
    ``True`` iff this source should have an ID assigned to it when tracing.

    If so, the ``source`` type must be ``ompt_data_t*``, and an ID will be
    assigned if its previous value is zero.  Defaults to ``False``.

    Should be ``True`` for callbacks dispatched when something is generated.
    """

    default_value: T.Optional[str] = None
    """Default value for this argument, if any."""

    def source_expr(self) -> str:
        """Get expression to access source arg."""
        if self.default_value:
            return f"a.{self.source.name}"
        else:
            return f"a.{self.source.name}.v"


@dataclasses.dataclass
class CallbackData:
    """
    A single callback is a function taking a number of arguments and either
    dispatching an OMPT callback or emitting an OMPT trace record, depending on
    which outcome is correct.

    Each callback gets an ``emit_NAME`` function, whose arguments are the
    sources of the ``data`` of that callback.  These data are then mapped into
    zero or more OMPT callback arguments or trace record fields, as
    appropriate.

    That ``emit_`` function is responsible for deciding when to or not to emit
    the actual callback/trace record based on the demands of the tool.
    """
    name: str
    """
    Name of this callback.  For instance, the value ``parallel_begin`` will
    result in ``emit_parallel_begin`` being generated along with the necessary
    machinery.
    """
    has_trace_record: bool
    """
    If ``False``, this callback will never emit a trace record.

    Defaults to ``True``.
    """
    typedef_name: str
    """
    Name of the ``ompt_callback_..._t`` type for this callback.  Defaults to
    ``"ompt_callback_{self.name}_t"``.
    """
    record_field_name: str
    """
    Name of the field in ``ompt_any_record_ompt`` union for this trace record.

    Defaults to ``self.name``.
    """
    data: T.List[Datum]
    """
    Data conveyed to the tool using this callback.
    """
    special: bool
    """If ``True``, inhibits emitting a callback."""

    @property
    def selector(self) -> T.Optional[Datum]:
        return next((datum for datum in self.data if datum.selector), None)



@T.overload
def pop_item(data: dict[T.Any, T.Any], key: str, wanted: T.Type[V]) -> V: ...
@T.overload
def pop_item(data: dict[T.Any, T.Any], key: str, wanted: T.Type[V],
             optional: T.Literal[True]) -> T.Optional[V]: ...
def pop_item(data: dict[T.Any, T.Any], key: str, wanted: T.Type[V],
             optional: bool = False) -> T.Optional[V]:
    v = data.pop(key, None)
    if v is None:
        if optional:
            return None
        raise RuntimeError(f"Required key {key!r} not present in {data}")
    if not isinstance(v, wanted):
        raise RuntimeError(f"Key {key!r} in {data} not {wanted}")

    return v


def ensure_empty(data: dict) -> None:
    if not data:
        return
    raise RuntimeError(f"Excess keys in object: {data!r}")


NONZERO_WHITESPACE = re.compile(r"\s+")


def parse_named_value(nv_dict: dict) -> NamedValue:
    type_ = pop_item(nv_dict, "type", str)
    # Normalize.
    type_ = (
        # Make all spaces single space.
        NONZERO_WHITESPACE.sub(" ", f" {type_} ")
        # Remove tags.  (Keep one space.)
        .replace(" struct ", " ")
        .replace(" enum ", " ")
        .replace(" class ", " ")
        .replace(" enum ", " ")
        # Glue all stars to the type itself
        .replace(" *", "*")
        # Remove trailing/leading spaces.
        .strip()
    )
    name = pop_item(nv_dict, "name", str)
    value = pop_item(nv_dict, "value", str, True)
    ensure_empty(nv_dict)
    return NamedValue(
        type=type_,
        name=name,
        value=value,
    )


def deref_type(ptr_type: str):
    if not ptr_type.endswith("*"):
        return ptr_type
    return (
        # Get rid of the star we just dereferenced.
        ptr_type.removesuffix("*")
        # Remove cv-qual
        .strip()
        .removeprefix("const ")
        .removeprefix("volatile ")
        .removeprefix("const ")
        .strip()
    )


def maybe_insert_conversion(src: NamedValue, dst: NamedValue):
    """
    Insert a well-known conversion from ``src`` to ``dst`` around
    ``dst.value`` if any.
    """
    if dst.type == src.type:
        return

    if dst.value is not None:
        # User added a conversion, don't do anything.
        return

    src_deref = deref_type(src.type)
    if src_deref == dst.type:
        # Dereference automatically.
        dst.value = "*" + dst.value_expr("$$")
    elif dst.type == "ompt_id_t" and src.type == "ompt_data_t":
        # omp_data_t on the device hold IDs.
        dst.value = dst.value_expr("$$") + ".value"
    elif dst.type == "ompt_id_t" and src_deref == "ompt_data_t":
        # omp_data_t on the device hold IDs.
        dst.value = f"get_id_from_data ({dst.value_expr('$$')})"
    elif src_deref == "gomp_task" and dst.type == "const ompt_frame_t*":
        dst.value = f"({dst.value_expr('$$')})->ompt.with ([] (auto i){{ return &i->frame; }})"
    elif src_deref == "gomp_task" and dst.type == "ompt_id_t":
        dst.value = f"get_gomp_task_id ({dst.value_expr('$$')})"
    elif src_deref == "gomp_task" and dst.type == "ompt_data_t*":
        dst.value = f"({dst.value_expr('$$')})->ompt.with ([] (auto i){{ return &i->task_data; }})"


def parse_named_value_list(
        nv_list: T.Optional[list[T.Any]],
        source: T.Optional[NamedValue]
) -> list[NamedValue]:
    if nv_list is None:
        if source is None:
            return []
        # Return copy in case of mutation.
        return [dataclasses.replace(source)]
    return [parse_named_value(x) for x in nv_list]


def maybe_insert_default(datum: Datum) -> None:
    """
    If ``datum`` is some well-known default value, add it.
    """
    match (datum.source.type, datum.source.name):
        case ("const void*", "codeptr_ra"):
            datum.default_value = "__builtin_return_address (0)"
        case ("ompt_data_t*", "parallel_data"):
            datum.default_value = "cur_team_parallel_data ()"
        case ("ompt_data_t*", "task_data"):
            datum.default_value = "ompt::task_data (gomp_thread ()->task)"
        case ("ompt_data_t*", "thread_data"):
            datum.default_value = "ompt::thread_data ()"


def parse_datum(datum: T.Any, has_trace_record: bool) -> Datum:
    if not isinstance(datum, dict):
        raise RuntimeError(f"Parse error: non-dict callback datum {datum!r}")
    source = parse_named_value(pop_item(datum, "source", dict))

    args = parse_named_value_list(pop_item(datum, "args", list, True), source)
    for a in args:
        maybe_insert_conversion(source, a)

    fields = parse_named_value_list(pop_item(datum, "fields", list, True),
                                   source if has_trace_record else None)
    for f in fields:
        maybe_insert_conversion(source, f)

    selector = pop_item(datum, "selector", str, True)
    if not (selector is None or selector in ALL_SELECTOR_SHAPES):
        raise RuntimeError(
            f"Selector type {selector!r} not one of {ALL_SELECTOR_SHAPES}"
        )

    assign_id = pop_item(datum, "assign_id", bool, True) is True
    if assign_id and source.type != "ompt_data_t*":
        raise RuntimeError(
            f"Datum {source.name!r} wants IDs assigned to non-data"
        )

    insert_default = "default_value" not in datum
    default_value = pop_item(datum, "default_value", str, True)

    ensure_empty(datum)

    d = Datum(
        source=source,
        args=args,
        fields=fields,
        selector=selector,
        assign_id=assign_id,
        default_value=default_value,
    )
    if insert_default:
        maybe_insert_default(d)
    return d


def parse_one_callback_data(cb_data: T.Any) -> CallbackData:
    """Covert ``cb_data`` into a ``CallbackData`` object.  Mutates it."""
    if not isinstance(cb_data, dict):
        raise RuntimeError(f"Parse error: non-dict callback data {cb_data!r}")
    name = pop_item(cb_data, "name", str)
    typedef_name = (pop_item(cb_data, "typedef_name", str, True)
                    or f"ompt_callback_{name}_t")
    record_field_name = (pop_item(cb_data, "record_field_name", str, True)
                         or name)
    has_trace_record = (pop_item(cb_data, "has_trace_record", bool, True)
                        is not False)
    special = pop_item(cb_data, "special", bool, True) is True

    data = [parse_datum(x, has_trace_record)
            for x in pop_item(cb_data, "data", list)]

    if not has_trace_record and any(d.fields for d in data):
        raise RuntimeError(f"Callback {name!r} has fields but no trace record")

    ensure_empty(cb_data)
    return CallbackData(
        name=name,
        typedef_name=typedef_name,
        record_field_name=record_field_name,
        has_trace_record = has_trace_record,
        special=special,
        data=data,
    )


def parse_callback_data(cb_data: T.Iterable[T.Any]) -> list[CallbackData]:
    return [parse_one_callback_data(x) for x in cb_data]


def main():
    parser = argparse.ArgumentParser(
        description="Generate data used for generating libgomp OMPT dispatch stubs",
    )
    parser.add_argument(
        "top_srcdir",
        help="Dir in which to find ompt-emit-stubs.h.j2."
    )
    parser.add_argument(
        "data_file",
        help="Data file to read dispatchers from"
    )
    args = parser.parse_args()

    with open(args.data_file, "rt") as base_file:
        callbacks = parse_callback_data(yaml.safe_load_all(base_file))

    # Loaded all callbacks.  Run the template
    env = Environment(
        loader=FileSystemLoader(args.top_srcdir),
        autoescape=select_autoescape(),

        # Make it nicer to edit in C++.
        block_start_string="/*{%",
        block_end_string="%}*/",

        variable_start_string="/*{{",
        variable_end_string="}}*/",

        comment_start_string="/*{#",
        comment_end_string="#}*/",

        line_statement_prefix="# ",
        line_comment_prefix="//#",

        keep_trailing_newline=True,
    )

    def is_endpoint(value: T.Any) -> bool:
        if isinstance(value, NamedValue):
            return value.type == "ompt_scope_endpoint_t"
        if isinstance(value, Datum):
            return is_endpoint(value.source)
        raise RuntimeError(
            f"is_endpoint takes Datum and NamedValue, got {value!r}"
        )

    env.tests["endpoint"] = is_endpoint

    template = env.get_template("ompt-emit-stubs.h.j2")
    print(template.render(callbacks=callbacks))


if __name__ == '__main__':
    main()
