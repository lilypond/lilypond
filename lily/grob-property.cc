/*
  This file is part of LilyPond, the GNU music typesetter.

  Copyright (C) 2002--2026 Han-Wen Nienhuys <hanwen@xs4all.nl>

  LilyPond is free software: you can redistribute it and/or modify
  it under the terms of the GNU General Public License as published by
  the Free Software Foundation, either version 3 of the License, or
  (at your option) any later version.

  LilyPond is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
  GNU General Public License for more details.

  You should have received a copy of the GNU General Public License
  along with LilyPond.  If not, see <http://www.gnu.org/licenses/>.
*/

/*
  Implement storage and manipulation of grob properties.
*/

#include "main.hh"
#include "input.hh"
#include "pointer-group-interface.hh"
#include "misc.hh"
#include "paper-score.hh"
#include "output-def.hh"
#include "spanner.hh"
#include "international.hh"
#include "item.hh"
#include "program-option.hh"
#include "profile.hh"
#include "unpure-pure-container.hh"
#include "warn.hh"
#include "protected-scm.hh"
#include "string-convert.hh"

#include <cstring>

Protected_scm grob_property_callback_stack (SCM_EOL);

extern bool debug_property_callbacks;

static void
print_property_callback_stack ()
{
  int frame = 0;
  for (SCM s = grob_property_callback_stack; scm_is_pair (s); s = scm_cdr (s))
    {
      SCM grob = scm_caar (s);
      SCM prop = scm_cadar (s);
      SCM callback = scm_caddar (s);
      message (String_convert::form_string (
        "  %d: %s.%s (%s)", frame++, unsmob<Grob> (grob)->name ().c_str (),
        ly_symbol2string (prop).c_str (),
        ly_scm_write_string (callback).c_str ()));
    }
}

static Protected_scm modification_callback (SCM_EOL);
static Protected_scm cache_callback (SCM_EOL);

/*
FIXME: this should use ly:set-option interface instead.
*/

SCM
check_debug_callback (SCM cb)
{
  if constexpr (CHECKING)
    {
      if (scm_is_false (cb))
        return SCM_EOL;

      LY_ASSERT_TYPE (ly_is_procedure, cb, 1);
      return cb;
    }
  else
    {
      warning (
        _ ("To use grob debug callbacks, configure with --enable-checking"));
      return SCM_EOL;
    }
}

LY_DEFINE (ly_set_grob_modification_callback,
           "ly:set-grob-modification-callback", 1, 0, 0, (SCM cb),
           R"(
Specify a procedure that gets called every time LilyPond modifies a grob
property.  The callback receives as arguments the grob that is being modified,
the name of the C++ file in which the modification was requested, the line
number in the C++ file in which the modification was requested, the name of the
function in which the modification was requested, the property to be changed,
and the new value for the property.  Call with @code{#f} as argument to unset
the callback.
           )")
{
  modification_callback = check_debug_callback (cb);
  return SCM_UNSPECIFIED;
}

LY_DEFINE (ly_set_property_cache_callback, "ly:set-property-cache-callback", 1,
           0, 0, (SCM cb),
           R"(
Specify a procedure that gets called whenever LilyPond calculates a callback
function and caches the result.  The callback receives as arguments the grob
whose property it is, the name of the property, the name of the callback that
calculated the property, and the new (cached) value of the property.  Call with
@code{#f} as argument to unset the callback.
           )")
{
  cache_callback = check_debug_callback (cb);
  return SCM_UNSPECIFIED;
}

void
Grob::instrumented_set_property (SCM sym, SCM v, char const *file, int line,
                                 char const *fun)
{
  if constexpr (CHECKING)
    {
      if (ly_is_procedure (modification_callback))
        {
          ly_call (modification_callback, self_scm (),
                   scm_from_locale_string (file), to_scm (line),
                   scm_from_latin1_string (fun), sym, v);
        }
    }

  internal_set_property (sym, v);
}

SCM
Grob::get_property_alist_chain (SCM def) const
{
  return ly_list (mutable_property_alist_, immutable_property_alist_, def);
}

extern void check_interfaces_for_property (Grob const *me, SCM sym);

void
Grob::internal_set_property (SCM sym, SCM v)
{
  internal_set_value_on_alist (&mutable_property_alist_, sym, v);
}

void
Grob::internal_set_value_on_alist (SCM *alist, SCM sym, SCM v)
{
  /* Perhaps we simply do the assq_set, but what the heck. */
  if (!is_live ())
    return;

  if (do_internal_type_checking_global)
    {
      if (!scm_is_eq (v, ly_symbol2scm ("calculation-in-progress")))
        type_check_value (sym, v, ly_symbol2scm ("backend-type?"), true);
      check_interfaces_for_property (this, sym);
    }

  *alist = scm_assq_set_x (*alist, sym, v);
}

SCM
Grob::internal_get_property_data (SCM sym) const
{
  if constexpr (CHECKING)
    {
      if (profile_property_accesses)
        note_property_access (&grob_property_lookup_table, sym);
    }

  SCM handle = scm_sloppy_assq (sym, mutable_property_alist_);
  if (scm_is_true (handle))
    return scm_cdr (handle);

  handle = scm_sloppy_assq (sym, immutable_property_alist_);

  if (do_internal_type_checking_global && scm_is_pair (handle))
    {
      type_check_value (sym, scm_cdr (handle), ly_symbol2scm ("backend-type?"), true);
      check_interfaces_for_property (this, sym);
    }

  return scm_is_false (handle) ? SCM_EOL : scm_cdr (handle);
}

static bool
is_bare_callback (SCM sym, SCM val)
{
  return ly_is_procedure (val)
         && !type_accepts_value (sym, val, ly_symbol2scm ("backend-type?"));
}

SCM
Grob::internal_get_property (SCM sym)
{
  SCM val = get_property_data (this, sym);

  if (scm_is_eq (val, ly_symbol2scm ("calculation-in-progress")))
    {
      programming_error (to_string_f (
        "cyclic dependency: calculation-in-progress encountered for %s.%s",
        name ().c_str (), ly_symbol2string (sym).c_str ()));
      if (debug_property_callbacks)
        {
          ::message ("backtrace: ");
          print_property_callback_stack ();
        }
    }

  bool is_callback;
  if (auto *upc = unsmob<Unpure_pure_container> (val))
    {
      val = upc->unpure_part ();
      is_callback = ly_is_procedure (val);   // always a callback
    }
  else
    is_callback = is_bare_callback (sym, val);
  if (is_callback)
    {
      auto *me = const_cast<Grob *> (this);
      val = me->try_callback_on_alist (&me->mutable_property_alist_, sym, val);
    }

  return val;
}

/* Unlike internal_get_property, this function does no caching. Use it, therefore, with caution. */
SCM
Grob::internal_get_pure_property (SCM sym, vsize start, vsize end)
{
  SCM val = internal_get_property_data (sym);
  if (is_bare_callback (sym, val))
    return call_pure_function (val, ly_list (self_scm ()), start, end);

  if (Unpure_pure_container *upc = unsmob<Unpure_pure_container> (val))
    {
      // Do cache, if the function is a single, unchanging callback
      if (upc->is_unchanging ())
        return internal_get_property (sym);
      else
        return call_pure_function (val, ly_list (self_scm ()), start, end);
    }

  return val;
}

SCM
Grob::internal_get_maybe_pure_property (SCM sym, bool pure, vsize start,
                                        vsize end)
{
  return pure ? internal_get_pure_property (sym, start, end)
              : internal_get_property (sym);
}

static SCM
checked_callback_result (SCM sym, SCM value)
{
  if (scm_is_eq (value, ly_symbol2scm ("calculation-in-progress")))
    return value;   // a cyclic read propagated through the callback; as before

  SCM bt = ly_symbol2scm ("backend-type?");
  if (ly_is_procedure (value))
    return type_check_value (sym, value, bt, false) ? value : SCM_EOL;
  if (do_internal_type_checking_global)
    type_check_value (sym, value, bt, false);
  return value;
}

SCM
Grob::try_callback_on_alist (SCM *alist, SCM sym, SCM proc)
{
  SCM marker = ly_symbol2scm ("calculation-in-progress");
  /*
    need to put a value in SYM to ensure that we don't get a
    cyclic call chain.
  */
  *alist = scm_assq_set_x (*alist, sym, marker);

  if (debug_property_callbacks)
    grob_property_callback_stack = scm_cons (ly_list (self_scm (), sym, proc),
                                             grob_property_callback_stack);

  // An unpure callback may be triggered while a pure calculation is going on,
  // but must not see its context.
  SCM value = Pure_context::apply_unpure (proc, ly_list (self_scm ()));

  if (debug_property_callbacks)
    grob_property_callback_stack = scm_cdr (grob_property_callback_stack);

  if constexpr (CHECKING)
    {
      if (ly_is_procedure (cache_callback))
        ly_call (cache_callback, self_scm (), sym, proc, value);
    }

  // Do not use internal_set_value to avoid double warnings
  value = checked_callback_result (sym, value);
  if (is_live ())
    {
      if (do_internal_type_checking_global)
        check_interfaces_for_property (this, sym);
      *alist = scm_assq_set_x (*alist, sym, value);
    }

  return value;
}

void
Grob::internal_set_object (SCM s, SCM v)
{
  /* Perhaps we simply do the assq_set, but what the heck. */
  if (!is_live ())
    return;

  object_alist_ = scm_assq_set_x (object_alist_, s, v);
}

void
Grob::internal_del_property (SCM sym)
{
  mutable_property_alist_ = scm_assq_remove_x (mutable_property_alist_, sym);
}

SCM
Grob::internal_get_object (SCM sym)
{
  if (profile_property_accesses)
    note_property_access (&grob_property_lookup_table, sym);

  SCM s = scm_sloppy_assq (sym, object_alist_);

  if (scm_is_true (s))
    {
      SCM val = scm_cdr (s);
      if (is_bare_callback (sym, val))
        {
          auto *me = const_cast<Grob *> (this);
          val = me->try_callback_on_alist (&me->object_alist_, sym, val);
        }

      return val;
    }

  return SCM_EOL;
}

bool
Grob::is_live () const
{
  return scm_is_pair (immutable_property_alist_);
}

bool
Grob::internal_has_interface (SCM k) const
{
  return scm_is_true (scm_c_memq (k, interfaces_));
}

SCM
call_pure_function (SCM value, SCM args, vsize start, vsize end)
{
  if (Unpure_pure_container *upc = unsmob<Unpure_pure_container> (value))
    {
      if (upc->is_unchanging ())
        {
          // A single callback is evaluated like an unpure one.
          value = upc->unpure_part ();

          if (ly_is_procedure (value))
            return Pure_context::apply_unpure (value, args);
          return value;
        }

      value = upc->pure_part ();

      if (ly_is_procedure (value))
        return Pure_context::apply (start, end, value, args);

      return value;
    }

  return ly_is_procedure (value) ? SCM_BOOL_F : value;
}
