/*
  This file is part of LilyPond, the GNU music typesetter.

  Copyright (C) 1997--2026 Han-Wen Nienhuys <hanwen@xs4all.nl>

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

#include "property-iterator.hh"

#include "context-def.hh"
#include "engraver-group.hh"
#include "global-context.hh"
#include "international.hh"
#include "lily-imports.hh"
#include "music.hh"

bool check_grob (Music *mus, SCM sym, Context *c);

/**
   There is no real processing to a property: just lookup the
   translation unit, and set the property.
*/
void
Property_iterator::process (Moment mom)
{
  Context *o = get_context ();
  Music *m = get_music ();
  SCM once = get_property (m, "once");

  if (!from_scm<bool> (once) || !mom.grace_part_)
    send_stream_event (o, "SetProperty", m->origin (),
                       ly_symbol2scm ("symbol"), get_property (m, "symbol"),
                       ly_symbol2scm ("value"), get_property (m, "value"),
                       ly_symbol2scm ("once"), once);
  else
    // We have a \once to process and are in loose grace timing, so the undo
    // will have to happen at the proper non-loose time.  We convert our local
    // time of zero (the desired end time) to global time.
    send_stream_event (
      o, "SetProperty", m->origin (), ly_symbol2scm ("symbol"),
      get_property (m, "symbol"), ly_symbol2scm ("value"),
      get_property (m, "value"), ly_symbol2scm ("once"), once,
      ly_symbol2scm ("pending-grace"), to_scm (global_time (Moment ())));

  Simple_music_iterator::process (mom);
}

void
Property_unset_iterator::process (Moment mom)
{
  Context *o = get_context ();
  Music *m = get_music ();
  SCM once = get_property (m, "once");

  if (!from_scm<bool> (once) || !mom.grace_part_)
    send_stream_event (o, "UnsetProperty", m->origin (),
                       ly_symbol2scm ("symbol"), get_property (m, "symbol"),
                       ly_symbol2scm ("once"), once);
  else
    // We have a \once to process and are in loose grace timing, so the undo
    // will have to happen at the proper non-loose time.  We convert our local
    // time of zero (the desired end time) to global time.
    send_stream_event (
      o, "UnsetProperty", m->origin (), ly_symbol2scm ("symbol"),
      get_property (m, "symbol"), ly_symbol2scm ("once"), once,
      ly_symbol2scm ("pending-grace"), to_scm (global_time (Moment ())));

  Simple_music_iterator::process (mom);
}

bool
check_grob (Music *mus, SCM sym, Context *ctx)
{
  bool g
    = from_scm<bool> (scm_object_property (sym, ly_symbol2scm ("is-grob?")));

  if (!g)
    {
      mus->warning (_f ("not a grob name, `%s'", ly_symbol2string (sym)));
      return false;
    }
  Context *c = ctx;
  // We don't warn if there is a possibility of a subcontext heeding the
  // override.  Checking for actual subcontexts is not reliable: they may get
  // created later.
  // What we really want is if (scm_is_pair (c->acceptance_.get_list ()))
  if (!c->is_bottom_context ())
    return true;
  // Find the innermost context creating the grob
  while (auto * eg = dynamic_cast<Engraver_group *> (c->implementation ()))
    {
      if (eg->creates_grob (sym))
        {
          // Why check for delegated grobs now instead of right at the start?
          // Because we want the typical cost for overrides to be just a single
          // hashtable check.  Delegated grobs are few.  Checking only when we
          // would otherwise warn means that the cost of checking stays
          // negligible.
          if (c != ctx && scm_is_false (Lily::delegated_grob_p (sym)))
            mus->warning (_f ("No %s in %s, did you mean %s.%s ?",
                              ly_symbol2string (sym).c_str (), ctx->context_name ().c_str (),
                              c->context_name ().c_str (), ly_symbol2string (sym).c_str ()));
          break;
        }
      c = c->get_parent ();
    }
  return true;
}

SCM
get_property_path (Music *m)
{
  SCM grob_property_path = get_property (m, "grob-property-path");

  SCM eprop = get_property (m, "grob-property");
  if (scm_is_symbol (eprop))
    {
      grob_property_path = ly_list (eprop);
    }

  return grob_property_path;
}

void
Push_property_iterator::process (Moment m)
{
  SCM sym = get_property (get_music (), "symbol");
  if (check_grob (get_music (), sym, get_context ()))
    {
      SCM grob_property_path = get_property_path (get_music ());
      SCM val = get_property (get_music (), "grob-value");
      SCM once = get_property (get_music (), "once");

      if (from_scm<bool> (get_property (get_music (), "pop-first"))
          && !from_scm<bool> (once))
        send_stream_event (
          get_context (), "Revert", origin (), ly_symbol2scm ("symbol"), sym,
          ly_symbol2scm ("property-path"), grob_property_path);

      if (!once || !m.grace_part_)
        send_stream_event (
          get_context (), "Override", origin (), ly_symbol2scm ("symbol"), sym,
          ly_symbol2scm ("property-path"), grob_property_path,
          ly_symbol2scm ("once"), once, ly_symbol2scm ("value"), val);
      else
        // We have a \once to process and are in loose grace timing, so the
        // undo will have to happen at the proper non-loose time.  We convert
        // our local time of zero (the desired end time) to global time.
        send_stream_event (
          get_context (), "Override", origin (), ly_symbol2scm ("symbol"), sym,
          ly_symbol2scm ("property-path"), grob_property_path,
          ly_symbol2scm ("once"), once, ly_symbol2scm ("value"), val,
          ly_symbol2scm ("pending-grace"), to_scm (global_time (Moment ())));
    }
  Simple_music_iterator::process (m);
}

void
Pop_property_iterator::process (Moment mom)
{
  Music *m = get_music ();
  SCM sym = get_property (m, "symbol");
  SCM once = get_property (m, "once");

  if (check_grob (m, sym, get_context ()))
    {
      SCM grob_property_path = get_property_path (m);

      if (!once || !mom.grace_part_)
        send_stream_event (
          get_context (), "Revert", m->origin (), ly_symbol2scm ("symbol"),
          sym, ly_symbol2scm ("once"), once, ly_symbol2scm ("property-path"),
          grob_property_path);
      else
        // We have a \once to process and are in loose grace timing, so the
        // undo will have to happen at the proper non-loose time.  We convert
        // our local time of zero (the desired end time) to global time.
        send_stream_event (
          get_context (), "Revert", m->origin (), ly_symbol2scm ("symbol"),
          sym, ly_symbol2scm ("once"), once, ly_symbol2scm ("property-path"),
          grob_property_path, ly_symbol2scm ("pending-grace"),
          to_scm (global_time (Moment ())));
    }
  Simple_music_iterator::process (mom);
}

IMPLEMENT_CTOR_CALLBACK (Pop_property_iterator);
IMPLEMENT_CTOR_CALLBACK (Push_property_iterator);
IMPLEMENT_CTOR_CALLBACK (Property_iterator);
IMPLEMENT_CTOR_CALLBACK (Property_unset_iterator);
