/*---------------------------------------------------------------------------
   Copyright (c) 2026 The ocaml-simdjson programmers. All rights reserved.
   Distributed under the ISC license, see terms at the end of the file.
  ---------------------------------------------------------------------------*/

/* simdjson's On-Demand API, for reading a few members of a document and
   skipping the rest through simdjson's structural index.

   On-Demand values are cursors into one forward-only pass over the
   document, not independent objects, so they are not handed to OCaml.
   They live in a small table of slots inside the parser, and OCaml names
   them by index, as registers. Every call is then a plain function of
   integers: no allocation, no custom block per value, nothing for the GC.

   A slot is stamped with the document it was filled from, and holds one
   kind of cursor. Using a slot from an earlier document, or of the wrong
   kind, is refused rather than handed to simdjson, where it would read
   positions that no longer exist. Any simdjson error poisons the document:
   every later call on it fails, and the caller's answer is to fall back to
   a full parse. */

#include <cstring>
#include <limits>
#include <new>
#include <string>
#include <string_view>

#include <simdjson.h>

extern "C" {
#include <caml/alloc.h>
#include <caml/custom.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
}

using namespace simdjson;

namespace {

enum kind : int {
  EMPTY,
  VALUE,
  OBJECT,
  ARRAY,
  ARRAY_ITER,
  OBJECT_ITER,
};

struct slot {
  kind k = EMPTY;
  uint64_t gen = 0;
  ondemand::value v;
  ondemand::object o;
  ondemand::array a;
  ondemand::array_iterator ai, ai_end;
  ondemand::object_iterator oi, oi_end;
  /* Advancing an iterator skips the element it is on, so it is advanced
     at the next call, once the caller has read that element. */
  bool started = false;
  /* The key of the field last read into this slot by object_next. */
  std::string_view key;
};

struct od {
  ondemand::parser parser;
  ondemand::document doc;
  std::string buf;
  uint64_t gen = 0; /* 0: no document yet */
  bool ok = false;
  size_t nslots;
  slot *slots;
};

#define Od_val(v) (*((od **)Data_custom_val(v)))

void finalize(value v)
{
  od *p = Od_val(v);
  delete[] p->slots;
  delete p;
}

struct custom_operations ops = {
  "simdjson.parser",
  finalize,
  custom_compare_default,
  custom_hash_default,
  custom_serialize_default,
  custom_deserialize_default,
  custom_compare_ext_default,
  custom_fixed_length_default,
};

/* The slot [i] if it holds a live cursor of kind [k]. */
slot *get(od *p, intnat i, kind k)
{
  if (!p->ok || i < 0 || (size_t)i >= p->nslots)
    return nullptr;
  slot *s = &p->slots[i];
  if (s->gen != p->gen || s->k != k)
    return nullptr;
  return s;
}

/* The slot [i], to be filled for the current document. */
slot *dst(od *p, intnat i)
{
  if (!p->ok || i < 0 || (size_t)i >= p->nslots)
    return nullptr;
  slot *s = &p->slots[i];
  s->k = EMPTY;
  s->gen = p->gen;
  return s;
}

bool fail(od *p)
{
  p->ok = false;
  return false;
}

/* A value of another type than asked leaves the pass where it was, so the
   document stays usable; anything else poisons it. */
bool mismatch(od *p, error_code e)
{
  if (e != INCORRECT_TYPE && e != NUMBER_OUT_OF_RANGE)
    fail(p);
  return false;
}

template <typename T, typename R> bool take(od *p, R &&r, T &out)
{
  if (std::forward<R>(r).get(out))
    return fail(p);
  return true;
}

} // namespace

extern "C" {

value sj_od_create(value vslots)
{
  CAMLparam1(vslots);
  CAMLlocal1(res);
  intnat n = Long_val(vslots);
  if (n <= 0)
    caml_invalid_argument("Simdjson.create: slots must be positive");
  od *p = new (std::nothrow) od;
  if (!p)
    caml_raise_out_of_memory();
  p->nslots = (size_t)n;
  p->slots = new (std::nothrow) slot[n];
  if (!p->slots) {
    delete p;
    caml_raise_out_of_memory();
  }
  res = caml_alloc_custom(&ops, sizeof(od *), 0, 1);
  Od_val(res) = p;
  CAMLreturn(res);
}

/* Copies [s] into the parser's padded buffer: simdjson reads up to
   SIMDJSON_PADDING bytes past the input, which an OCaml string does not
   guarantee it owns. */
intnat sj_od_iterate(value vp, value vs)
{
  od *p = Od_val(vp);
  size_t n = caml_string_length(vs);
  p->gen++;
  p->ok = false;
  if (p->buf.size() < n + SIMDJSON_PADDING)
    p->buf.resize(n + SIMDJSON_PADDING);
  std::memcpy(p->buf.data(), String_val(vs), n);
  if (p->parser.iterate(p->buf.data(), n, p->buf.size()).get(p->doc))
    return false;
  p->ok = true;
  return true;
}

value sj_od_iterate_byte(value vp, value vs)
{
  return Val_bool(sj_od_iterate(vp, vs));
}

intnat sj_od_ok(value vp)
{
  return Od_val(vp)->ok;
}

value sj_od_ok_byte(value vp)
{
  return Val_bool(sj_od_ok(vp));
}

intnat sj_od_root_object(value vp, intnat d)
{
  od *p = Od_val(vp);
  slot *s = dst(p, d);
  if (!s || !take(p, p->doc.get_object(), s->o))
    return false;
  s->k = OBJECT;
  return true;
}

value sj_od_root_object_byte(value vp, value d)
{
  return Val_bool(sj_od_root_object(vp, Long_val(d)));
}

intnat sj_od_root_array(value vp, intnat d)
{
  od *p = Od_val(vp);
  slot *s = dst(p, d);
  if (!s || !take(p, p->doc.get_array(), s->a))
    return false;
  s->k = ARRAY;
  return true;
}

value sj_od_root_array_byte(value vp, value d)
{
  return Val_bool(sj_od_root_array(vp, Long_val(d)));
}

/* Whether the whole document has been read. Only meaningful once the root
   has been walked to its end. */
intnat sj_od_at_end(value vp)
{
  od *p = Od_val(vp);
  return p->ok && p->doc.at_end();
}

value sj_od_at_end_byte(value vp)
{
  return Val_bool(sj_od_at_end(vp));
}

/* The member [key] of the object in [o], into [d]. Absent is not an error:
   it returns false and leaves the document usable. */
intnat sj_od_find_field(value vp, intnat o, value vkey, intnat d)
{
  od *p = Od_val(vp);
  slot *so = get(p, o, OBJECT);
  if (!so)
    return false;
  std::string_view key(String_val(vkey), caml_string_length(vkey));
  ondemand::value v;
  error_code e = so->o.find_field_unordered(key).get(v);
  if (e == NO_SUCH_FIELD)
    return false;
  if (e)
    return fail(p);
  slot *s = dst(p, d);
  if (!s)
    return false;
  s->v = v;
  s->k = VALUE;
  return true;
}

value sj_od_find_field_byte(value vp, value o, value vkey, value d)
{
  return Val_bool(sj_od_find_field(vp, Long_val(o), vkey, Long_val(d)));
}

intnat sj_od_get_object(value vp, intnat v, intnat d)
{
  od *p = Od_val(vp);
  slot *sv = get(p, v, VALUE);
  if (!sv)
    return false;
  ondemand::object o;
  if (!take(p, sv->v.get_object(), o))
    return false;
  slot *s = dst(p, d);
  if (!s)
    return false;
  s->o = o;
  s->k = OBJECT;
  return true;
}

value sj_od_get_object_byte(value vp, value v, value d)
{
  return Val_bool(sj_od_get_object(vp, Long_val(v), Long_val(d)));
}

intnat sj_od_get_array(value vp, intnat v, intnat d)
{
  od *p = Od_val(vp);
  slot *sv = get(p, v, VALUE);
  if (!sv)
    return false;
  ondemand::array a;
  if (!take(p, sv->v.get_array(), a))
    return false;
  slot *s = dst(p, d);
  if (!s)
    return false;
  s->a = a;
  s->k = ARRAY;
  return true;
}

value sj_od_get_array_byte(value vp, value v, value d)
{
  return Val_bool(sj_od_get_array(vp, Long_val(v), Long_val(d)));
}

/* The JSON type of a value, as [Kind.t]'s constructors in order: array,
   object, number, string, boolean, null; -1 on error. */
intnat sj_od_kind(value vp, intnat v)
{
  od *p = Od_val(vp);
  slot *sv = get(p, v, VALUE);
  if (!sv)
    return -1;
  ondemand::json_type t;
  if (!take(p, sv->v.type(), t))
    return -1;
  switch (t) {
  case ondemand::json_type::array:
    return 0;
  case ondemand::json_type::object:
    return 1;
  case ondemand::json_type::number:
    return 2;
  case ondemand::json_type::string:
    return 3;
  case ondemand::json_type::boolean:
    return 4;
  case ondemand::json_type::null:
    return 5;
  default:
    fail(p);
    return -1;
  }
}

value sj_od_kind_byte(value vp, value v)
{
  return Val_long(sj_od_kind(vp, Long_val(v)));
}

/* A string value, unescaped, as [Some s]; [None] on anything else, which
   for a value of another type is not an error. The one call that
   allocates, and only the result. */
value sj_od_string(value vp, value v)
{
  CAMLparam2(vp, v);
  CAMLlocal1(str);
  od *p = Od_val(vp);
  slot *sv = get(p, Long_val(v), VALUE);
  std::string_view sv_str;
  if (!sv)
    CAMLreturn(Val_none);
  if (error_code e = sv->v.get_string().get(sv_str)) {
    mismatch(p, e);
    CAMLreturn(Val_none);
  }
  str = caml_alloc_initialized_string(sv_str.size(), sv_str.data());
  CAMLreturn(caml_alloc_some(str));
}

/* A string of plain decimal digits read as an integer: the form venues
   send timestamps and ids in. [min_int] for anything else -- a sign, a
   point, too many digits for an OCaml int -- and for a non-string. Not an
   error: the document stays usable. */
intnat sj_od_int_of_digits(value vp, intnat v)
{
  const intnat none = Min_long;
  od *p = Od_val(vp);
  slot *sv = get(p, v, VALUE);
  if (!sv)
    return none;
  std::string_view s;
  if (error_code e = sv->v.get_string().get(s)) {
    mismatch(p, e);
    return none;
  }
  if (s.empty() || s.size() > 18)
    return none;
  intnat acc = 0;
  for (char c : s) {
    if (c < '0' || c > '9')
      return none;
    acc = acc * 10 + (c - '0');
  }
  return acc;
}

value sj_od_int_of_digits_byte(value vp, value v)
{
  return Val_long(sj_od_int_of_digits(vp, Long_val(v)));
}

/* A JSON integer that fits an OCaml int; [min_int] otherwise, which for a
   value of another type is not an error. */
intnat sj_od_int(value vp, intnat v)
{
  const intnat none = Min_long;
  od *p = Od_val(vp);
  slot *sv = get(p, v, VALUE);
  if (!sv)
    return none;
  int64_t i;
  if (error_code e = sv->v.get_int64().get(i)) {
    mismatch(p, e);
    return none;
  }
  if (i < Min_long || i > Max_long)
    return none;
  return (intnat)i;
}

value sj_od_int_byte(value vp, value v)
{
  return Val_long(sj_od_int(vp, Long_val(v)));
}

double sj_od_float(value vp, intnat v)
{
  od *p = Od_val(vp);
  slot *sv = get(p, v, VALUE);
  double d;
  if (!sv || !take(p, sv->v.get_double(), d))
    return std::numeric_limits<double>::quiet_NaN();
  return d;
}

value sj_od_float_byte(value vp, value v)
{
  return caml_copy_double(sj_od_float(vp, Long_val(v)));
}

/* Start iterating the array in [a], with the iterator in [it]. */
intnat sj_od_array_start(value vp, intnat a, intnat it)
{
  od *p = Od_val(vp);
  slot *sa = get(p, a, ARRAY);
  if (!sa)
    return false;
  ondemand::array_iterator b, e;
  if (!take(p, sa->a.begin(), b) || !take(p, sa->a.end(), e))
    return false;
  slot *s = dst(p, it);
  if (!s)
    return false;
  s->ai = b;
  s->ai_end = e;
  s->started = false;
  s->k = ARRAY_ITER;
  return true;
}

value sj_od_array_start_byte(value vp, value a, value it)
{
  return Val_bool(sj_od_array_start(vp, Long_val(a), Long_val(it)));
}

/* The next element into [d]; false at the end of the array, or on error
   (see [ok]). */
intnat sj_od_array_next(value vp, intnat it, intnat d)
{
  od *p = Od_val(vp);
  slot *si = get(p, it, ARRAY_ITER);
  if (!si)
    return false;
  if (si->started)
    ++si->ai;
  si->started = true;
  if (!(si->ai != si->ai_end))
    return false;
  ondemand::value v;
  if (!take(p, *si->ai, v))
    return false;
  slot *s = dst(p, d);
  if (!s)
    return false;
  s->v = v;
  s->k = VALUE;
  return true;
}

value sj_od_array_next_byte(value vp, value it, value d)
{
  return Val_bool(sj_od_array_next(vp, Long_val(it), Long_val(d)));
}

intnat sj_od_object_start(value vp, intnat o, intnat it)
{
  od *p = Od_val(vp);
  slot *so = get(p, o, OBJECT);
  if (!so)
    return false;
  ondemand::object_iterator b, e;
  if (!take(p, so->o.begin(), b) || !take(p, so->o.end(), e))
    return false;
  slot *s = dst(p, it);
  if (!s)
    return false;
  s->oi = b;
  s->oi_end = e;
  s->started = false;
  s->k = OBJECT_ITER;
  return true;
}

value sj_od_object_start_byte(value vp, value o, value it)
{
  return Val_bool(sj_od_object_start(vp, Long_val(o), Long_val(it)));
}

/* The next member's value into [d], its key readable with [key_is]; false
   at the end of the object, or on error (see [ok]). */
intnat sj_od_object_next(value vp, intnat it, intnat d)
{
  od *p = Od_val(vp);
  slot *si = get(p, it, OBJECT_ITER);
  if (!si)
    return false;
  if (si->started)
    ++si->oi;
  si->started = true;
  if (!(si->oi != si->oi_end))
    return false;
  ondemand::field f;
  if (!take(p, *si->oi, f))
    return false;
  std::string_view key;
  if (!take(p, f.unescaped_key(), key))
    return false;
  slot *s = dst(p, d);
  if (!s)
    return false;
  s->v = f.value();
  s->key = key;
  s->k = VALUE;
  return true;
}

value sj_od_object_next_byte(value vp, value it, value d)
{
  return Val_bool(sj_od_object_next(vp, Long_val(it), Long_val(d)));
}

/* Whether the value in [v] was read by [object_next] under [key]. */
intnat sj_od_key_is(value vp, intnat v, value vkey)
{
  od *p = Od_val(vp);
  slot *sv = get(p, v, VALUE);
  if (!sv)
    return false;
  return sv->key == std::string_view(String_val(vkey), caml_string_length(vkey));
}

value sj_od_key_is_byte(value vp, value v, value vkey)
{
  return Val_bool(sj_od_key_is(vp, Long_val(v), vkey));
}

} /* extern "C" */

/*---------------------------------------------------------------------------
   Copyright (c) 2026 The ocaml-simdjson programmers

   Permission to use, copy, modify, and/or distribute this software for any
   purpose with or without fee is hereby granted, provided that the above
   copyright notice and this permission notice appear in all copies.

   THE SOFTWARE IS PROVIDED "AS IS" AND THE AUTHOR DISCLAIMS ALL WARRANTIES
   WITH REGARD TO THIS SOFTWARE INCLUDING ALL IMPLIED WARRANTIES OF
   MERCHANTABILITY AND FITNESS. IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR
   ANY SPECIAL, DIRECT, INDIRECT, OR CONSEQUENTIAL DAMAGES OR ANY DAMAGES
   WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS, WHETHER IN AN
   ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION, ARISING OUT OF
   OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS SOFTWARE.
  ---------------------------------------------------------------------------*/
