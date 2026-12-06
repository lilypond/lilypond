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

#include "stem-tremolo.hh"

#include "spanner.hh"
#include "beam.hh"
#include "directional-element-interface.hh"
#include "international.hh"
#include "item.hh"
#include "lookup.hh"
#include "note-collision.hh"
#include "note-column.hh"
#include "output-def.hh"
#include "staff-symbol-referencer.hh"
#include "staff-symbol.hh"
#include "stem.hh"
#include "warn.hh"

MAKE_SCHEME_CALLBACK (Stem_tremolo, calc_cross_staff,
                      "ly:stem-tremolo::calc-cross-staff", 1)
SCM
Stem_tremolo::calc_cross_staff (SCM smob)
{
  auto *const me = LY_ASSERT_SMOB (Grob, smob, 1);
  Grob *stem = unsmob<Grob> (get_object (me, "stem"));
  return get_property (stem, "cross-staff");
}

MAKE_SCHEME_CALLBACK (Stem_tremolo, calc_slope, "ly:stem-tremolo::calc-slope",
                      1)
SCM
Stem_tremolo::calc_slope (SCM smob)
{
  auto *const me = LY_ASSERT_SMOB (Grob, smob, 1);
  Grob *stem = unsmob<Grob> (get_object (me, "stem"));
  Spanner *beam = Stem::get_beam (stem);

  SCM style = get_property (me, "style");

  if (beam && !scm_is_eq (style, ly_symbol2scm ("constant")))
    {
      Real dy = 0;
      SCM s = get_property (beam, "quantized-positions");
      if (is_number_pair (s))
        dy = -from_scm<double> (scm_car (s)) + from_scm<double> (scm_cdr (s));

      Grob *s2 = Beam::last_normal_stem (beam);
      Grob *s1 = Beam::first_normal_stem (beam);

      Grob *common = s1->common_refpoint (s2, X_AXIS);
      Real dx = s2->relative_coordinate (common, X_AXIS)
                - s1->relative_coordinate (common, X_AXIS);

      return to_scm (dx != 0.0 ? dy / dx : 0);
    }
  else
    /* down stems with flags should have more sloped trems (helps avoid
       flag/stem collisions without making the stem very long) */
    return to_scm ((Stem::duration_log (stem) >= 3
                    && get_grob_direction (me) == DOWN && !beam)
                     ? 0.40
                     : 0.25);
}

MAKE_SCHEME_CALLBACK (Stem_tremolo, calc_width, "ly:stem-tremolo::calc-width",
                      1)
SCM
Stem_tremolo::calc_width (SCM smob)
{
  auto *const me = LY_ASSERT_SMOB (Grob, smob, 1);
  Grob *stem = unsmob<Grob> (get_object (me, "stem"));
  Direction dir = get_grob_direction (me);
  bool beam = Stem::get_beam (stem);
  bool flag = Stem::duration_log (stem) >= 3 && !beam;

  /* beamed stems and up-stems with flags have shorter tremolos */
  return to_scm (((dir == UP && flag) || beam) ? 1.0 : 1.5);
}

MAKE_SCHEME_CALLBACK (Stem_tremolo, calc_shape, "ly:stem-tremolo::calc-shape",
                      1)
SCM
Stem_tremolo::calc_shape (SCM smob)
{
  auto *const me = LY_ASSERT_SMOB (Grob, smob, 1);
  Grob *stem = unsmob<Grob> (get_object (me, "stem"));
  Direction dir = get_grob_direction (me);
  bool beam = Stem::get_beam (stem);
  bool flag = Stem::duration_log (stem) >= 3 && !beam;
  SCM style = get_property (me, "style");

  return ly_symbol2scm (!scm_is_eq (style, ly_symbol2scm ("constant"))
                            && ((dir == UP && flag) || beam)
                          ? "rectangle"
                          : "beam-like");
}

Real
Stem_tremolo::get_beam_translation (Grob *me)
{
  Grob *stem = unsmob<Grob> (get_object (me, "stem"));
  Spanner *beam = Stem::get_beam (stem);

  return (beam && beam->is_live ())
           ? Beam::get_beam_translation (beam)
           : (Staff_symbol_referencer::staff_space (me)
              * from_scm<double> (get_property (me, "length-fraction"), 1.0)
              * 0.81);
}

Stencil
Stem_tremolo::raw_stencil (Grob *me, Real slope, Direction dir)
{
  Real ss = Staff_symbol_referencer::staff_space (me);
  Real thick = from_scm<double> (get_property (me, "beam-thickness"), 1);
  Real width = from_scm<double> (get_property (me, "beam-width"), 1);
  Real blot = me->layout ()->get_dimension (ly_symbol2scm ("blot-diameter"));
  SCM shape = get_property (me, "shape");
  if (!scm_is_symbol (shape))
    shape = ly_symbol2scm ("beam-like");

  width *= ss;
  thick *= ss;

  Stencil a;
  if (scm_is_eq (shape, ly_symbol2scm ("rectangle")))
    a = Lookup::rotated_box (slope, width, thick, blot);
  else
    a = Lookup::beam (slope, width, thick, blot);

  a.align_to (X_AXIS, CENTER);
  a.align_to (Y_AXIS, CENTER);

  int tremolo_flags = from_scm (get_property (me, "flag-count"), 0);
  if (!tremolo_flags)
    {
      programming_error ("no tremolo flags");

      me->suicide ();
      return Stencil ();
    }

  Real beam_translation = get_beam_translation (me);

  Stencil mol;
  for (int i = 0; i < tremolo_flags; i++)
    {
      Stencil b (a);
      b.translate_axis (beam_translation * i * dir * -1, Y_AXIS);
      mol.add_stencil (b);
    }
  return mol;
}

/* The nearest to the note head that the center of the innermost stroke may
   be, in staff-space-scaled units: one staff space from the edge of the
   extremal head on the DIR side, taking the head to be one staff space tall,
   and one staff space from any ledger line of that head on the DIR side, so
   that the strokes do not crowd the ledger lines between the head and the
   staff.  -DIR * infinity if there is no head.  */
static Real
innermost_stroke_limit (Grob *me, Direction dir)
{
  Grob *stem = unsmob<Grob> (get_object (me, "stem"));
  auto *head = dynamic_cast<Item *> (Stem::extremal_heads (stem)[dir]);
  if (!head)
    return -dir * infinity_f;
  Real half_space = Staff_symbol_referencer::staff_space (stem) / 2;
  Real space = 2 * half_space;
  int pos = Staff_symbol_referencer::get_rounded_position (head);
  Real limit = pos * half_space + dir * 1.5 * space;
  if (Grob *staff = Staff_symbol_referencer::get_staff_symbol (stem))
    for (Real ledger : Staff_symbol::ledger_positions (staff, pos, head))
      if (dir * (ledger - pos) >= 0)
        limit
          = dir * std::max (dir * limit, dir * ledger * half_space + space);
  return limit;
}

/* The distance between the centers of the outermost and innermost strokes.  */
static Real
stroke_group_extent (Grob *me)
{
  int strokes = from_scm (get_property (me, "flag-count"), 0);
  return std::max (strokes - 1, 0) * Stem_tremolo::get_beam_translation (me);
}

/* The range that the strokes on a beamed stem can occupy, estimated before
   the beam is positioned.  The strokes are never closer to the note head
   than innermost_stroke_limit allows, and never further from it than just
   inside the beam (see y_offset).  The stem end is not yet known,
   so take whichever of its estimate and its ideal end for the beam is
   further from the head.  */
static Interval
pure_beamed_extent (Grob *me)
{
  Item *stem = unsmob<Item> (get_object (me, "stem"));
  Direction dir = get_grob_direction (me);
  Grob *head = Stem::extremal_heads (stem)[dir];
  Interval ph = stem->pure_y_extent (stem, 0, INT_MAX);
  if (!head || ph.is_empty ())
    return Interval ();

  Real translation = Stem_tremolo::get_beam_translation (me);
  // The slope is not known yet either; estimate it as pure_height does.
  Real stack
    = Stem_tremolo::untranslated_stencil (me, 0.35).extent (Y_AXIS).length ();
  Real stroke = stack - stroke_group_extent (me);

  Real near_edge = innermost_stroke_limit (me, dir) - dir * stroke / 2;

  Real stem_end = ph[dir];
  Stem_info si = Stem::get_stem_info (stem);
  if (dir * si.ideal_y_ > dir * stem_end)
    stem_end = si.ideal_y_;
  int beam_count = Stem::beam_multiplicity (stem).length () + 1;
  Real far_edge = stem_end - dir * std::max (beam_count, 1) * translation
                  + dir * stroke / 2;

  Interval range;
  range.add_point (near_edge);
  range.add_point (far_edge);
  return range;
}

MAKE_SCHEME_CALLBACK (Stem_tremolo, pure_height,
                      "ly:stem-tremolo::pure-height", 1);
SCM
Stem_tremolo::pure_height (SCM smob)
{
  Item *me = unsmob<Item> (smob);

  /*
    Cannot use the real slope, since it looks at the Beam.
   */
  Stencil s1 (untranslated_stencil (me, 0.35));
  Item *stem = unsmob<Item> (get_object (me, "stem"));
  if (!stem)
    return to_scm (s1.extent (Y_AXIS));

  Spanner *beam = Stem::get_beam (stem);

  if (!beam)
    return to_scm (s1.extent (Y_AXIS));

  // Centered, to go with pure_calc_y_offset (see y_offset).
  Interval range = pure_beamed_extent (me);
  if (range.is_empty ())
    return to_scm (s1.extent (Y_AXIS));
  return to_scm (range - range.center ());
}

MAKE_SCHEME_CALLBACK (Stem_tremolo, width, "ly:stem-tremolo::width", 1);
SCM
Stem_tremolo::width (SCM smob)
{
  auto *const me = LY_ASSERT_SMOB (Grob, smob, 1);

  /*
    Cannot use the real slope, since it looks at the Beam.
   */
  Stencil s1 (untranslated_stencil (me, 0.35));

  return to_scm (s1.extent (X_AXIS));
}

Real
Stem_tremolo::vertical_length (Grob *me)
{
  return untranslated_stencil (me, 0.35).extent (Y_AXIS).length ();
}

/* Whether the stem is fitted to the tremolo strokes: strokes on the stem of
   a half note or shorter, beamed or without flags.  */
bool
Stem_tremolo::fits_stem (Grob *me)
{
  Grob *stem = unsmob<Grob> (get_object (me, "stem"));
  if (!stem)
    return false;
  if (Stem::duration_log (stem) < 1)
    return false;
  // Stems with flags are not fitted yet.
  bool flagged = Stem::duration_log (stem) >= 3 && !Stem::get_beam (stem);
  if (flagged)
    return false;
  if (!Stem::head_count (stem))
    return false;
  return from_scm (get_property (me, "flag-count"), 0) >= 1;
}

/* The distance from the end of an unbeamed stem, before it is lengthened
   for the strokes, to the center of the outermost stroke: one staff space.  */
static Real
stroke_inset (Grob *me)
{
  Grob *stem = unsmob<Grob> (get_object (me, "stem"));
  return Staff_symbol_referencer::staff_space (stem);
}

/* The nearest to the note head that the inner edge of the innermost beam
   may be on a beamed stem with direction DIR, in staff-space-scaled units:
   beyond the innermost stroke (see innermost_stroke_limit), the strokes
   themselves, and the gap between two strokes.  It does not read the
   direction of the stem, which Beam::consider_auto_knees has yet to set
   when it calls this.  -DIR * infinity if there is no head.  */
Real
Stem_tremolo::innermost_beam_limit (Grob *me, Direction dir)
{
  Grob *stem = unsmob<Grob> (get_object (me, "stem"));
  Real ss = Staff_symbol_referencer::staff_space (stem);
  Real translation = get_beam_translation (me);
  Real thickness
    = from_scm<double> (get_property (me, "beam-thickness"), 0.48) * ss;
  return innermost_stroke_limit (me, dir)
         + dir * (stroke_group_extent (me) + translation - thickness / 2);
}

/* The free stem length, from the center of the extremal note head to the
   innermost beam, that the strokes on a beamed stem need (see
   innermost_beam_limit).  */
Real
Stem_tremolo::beamed_free_length (Grob *me)
{
  Grob *stem = unsmob<Grob> (get_object (me, "stem"));
  Direction dir = get_grob_direction (stem);
  Grob *head = Stem::extremal_heads (stem)[dir];
  if (!head)
    return 0.0;
  Real ss = Staff_symbol_referencer::staff_space (stem);
  Real head_y = Staff_symbol_referencer::get_position (head) * ss / 2;
  return dir * (innermost_beam_limit (me, dir) - head_y);
}

/* The position of the outermost tremolo stroke on an unbeamed stem whose
   end, before it is lengthened for the strokes, is STEM_END, in
   staff-space-scaled units: stroke_inset from the stem end, or further from
   the note head if the innermost stroke would not be clear of the head and
   its ledger lines (see innermost_stroke_limit).  */
Real
Stem_tremolo::stroke_position (Grob *me, Real stem_end)
{
  Grob *stem = unsmob<Grob> (get_object (me, "stem"));
  Direction dir = get_grob_direction (stem);
  Real y = stem_end - dir * stroke_inset (me);
  Real limit
    = innermost_stroke_limit (me, dir) + dir * stroke_group_extent (me);
  return dir * limit > dir * y ? limit : y;
}

/* The stem end STEM_END, in staff-space-scaled units, lengthened if
   necessary so that it extends stroke_inset beyond the outermost stroke
   (see stroke_position).  */
Real
Stem_tremolo::fitted_stem_end (Grob *me, Real stem_end)
{
  Grob *stem = unsmob<Grob> (get_object (me, "stem"));
  Direction dir = get_grob_direction (stem);
  Real required = stroke_position (me, stem_end) + dir * stroke_inset (me);
  return dir * required > dir * stem_end ? required : stem_end;
}

/* The position of the outermost stroke of a note without a visible stem (a
   whole note, or a note whose stem is not printed), in staff-space-scaled
   units.  The strokes are placed as they would be on an unbeamed stem 2.5
   staff spaces long, extended to the middle of the staff as stems are,
   without lengthening it: rather, as the note moves away from the staff, the
   strokes stop once they are centered on the staff.  They are kept clear of
   the note head and its ledger lines.  */
static Real
stemless_stroke_position (Grob *me, Direction dir)
{
  Grob *stem = unsmob<Grob> (get_object (me, "stem"));
  Grob *head = Stem::extremal_heads (stem)[dir];
  Real ss = Staff_symbol_referencer::staff_space (stem);
  Real half_space = ss / 2;
  Real extent = stroke_group_extent (me);
  auto further = [dir] (Real a, Real b) { return dir * a > dir * b ? a : b; };

  // Shorter than a quarter-note stem, so that a single stroke is as close
  // to the head as innermost_stroke_limit allows.
  Real length = 2.5 * ss;
  Real head_y
    = head ? Staff_symbol_referencer::get_position (head) * half_space : 0.0;
  Real stem_end = head_y + dir * length;
  // As in Stem::internal_calc_stem_end_position.
  if (!from_scm<bool> (get_property (stem, "no-stem-extend"))
      && dir * stem_end < 0)
    stem_end = 0.0;

  Real y = stem_end - dir * ss;
  Grob *staff = Staff_symbol_referencer::get_staff_symbol (stem);
  Interval lines = staff ? Staff_symbol::line_span (staff) : Interval ();
  if (!lines.is_empty ())
    y = further (y, lines.center () * half_space + dir * extent / 2);
  return further (y, innermost_stroke_limit (me, dir) + dir * extent);
}

Stencil
Stem_tremolo::untranslated_stencil (Grob *me, Real slope)
{
  Grob *stem = unsmob<Grob> (get_object (me, "stem"));
  if (!stem)
    {
      programming_error ("no stem for stem-tremolo");
      return Stencil ();
    }

  Direction dir = get_grob_direction (me);

  bool whole_note = Stem::duration_log (stem) <= 0;

  /* for a whole note, we position relative to the notehead, so we want the
     stencil aligned on the flag closest to the head */
  Direction stencil_dir = whole_note ? -dir : dir;
  return raw_stencil (me, slope, stencil_dir);
}

MAKE_SCHEME_CALLBACK (Stem_tremolo, calc_y_offset,
                      "ly:stem-tremolo::calc-y-offset", 1);
SCM
Stem_tremolo::calc_y_offset (SCM smob)
{
  auto *const me = LY_ASSERT_SMOB (Grob, smob, 1);
  return to_scm (y_offset (me, false));
}

MAKE_SCHEME_CALLBACK (Stem_tremolo, pure_calc_y_offset,
                      "ly:stem-tremolo::pure-calc-y-offset", 1);
SCM
Stem_tremolo::pure_calc_y_offset (SCM smob)
{
  auto *const me = LY_ASSERT_SMOB (Grob, smob, 1);
  return to_scm (y_offset (me, true));
}

MAKE_SCHEME_CALLBACK (Stem_tremolo, calc_direction,
                      "ly:stem-tremolo::calc-direction", 1);
SCM
Stem_tremolo::calc_direction (SCM smob)
{
  Item *me = unsmob<Item> (smob);

  Item *stem = unsmob<Item> (get_object (me, "stem"));
  if (!stem)
    return to_scm (CENTER);

  Direction stemdir = get_grob_direction (stem);

  std::vector<int> nhp = Stem::note_head_positions (stem);
  /*
   * We re-decide stem-dir if there may be collisions with other
   * note heads in the staff.
   */
  Grob *maybe_nc = stem->get_x_parent ()->get_x_parent ();
  bool whole_note = Stem::duration_log (stem) <= 0;
  if (whole_note && has_interface<Note_collision_interface> (maybe_nc))
    {
      Drul_array<bool> avoid_me;
      std::vector<int> all_nhps
        = Note_collision_interface::note_head_positions (maybe_nc);
      if (all_nhps[0] < nhp[0])
        avoid_me[DOWN] = true;
      if (all_nhps.back () > nhp.back ())
        avoid_me[UP] = true;
      if (avoid_me[stemdir])
        {
          stemdir = -stemdir;
          if (avoid_me[stemdir])
            {
              me->warning (
                _ ("Whole-note tremolo may collide with simultaneous notes."));
              stemdir = -stemdir;
            }
        }
    }
  return to_scm (stemdir);
}

Real
Stem_tremolo::y_offset (Grob *me, bool pure)
{
  Item *stem = unsmob<Item> (get_object (me, "stem"));
  if (!stem)
    return 0.0;

  Direction dir = get_grob_direction (me);
  Spanner *beam = Stem::get_beam (stem);

  if (fits_stem (me) && !beam)
    {
      Real half_space = Staff_symbol_referencer::staff_space (stem) / 2;
      Real fitted_end
        = Stem::internal_calc_stem_end_position (stem, false) * half_space;
      Real actual_end = (pure ? stem->pure_y_extent (stem, 0, INT_MAX)
                              : stem->extent (stem, Y_AXIS))[dir];
      // The stem was fitted to the strokes (Stem::internal_calc_stem_end_
      // position): place them stroke_inset from its end, but no closer to
      // the head than innermost_stroke_limit.  Where the stem was
      // lengthened for them, this is where they were fitted; where it was
      // extended to the middle line anyway, they fit without lengthening it
      // again.
      if (std::abs (fitted_end - actual_end) < 1e-3)
        {
          Real y = actual_end - dir * stroke_inset (me);
          Real limit = innermost_stroke_limit (me, dir)
                       + dir * stroke_group_extent (me);
          return dir * limit > dir * y ? limit : y;
        }

      // The stem length was overridden, so the stem was not fitted to the
      // strokes.  Place them from the actual stem end.  An invisible stem
      // (e.g., on a TabStaff) has no end; it is treated like a stemless note
      // below.
      if (!std::isinf (actual_end))
        return actual_end - dir * stroke_inset (me);
    }

  Real beam_translation = get_beam_translation (me);

  int beam_count = beam ? (Stem::beam_multiplicity (stem).length () + 1) : 0;

  if (pure && beam)
    {
      // The center of the estimated range; pure_height is centered on it.
      Interval range = pure_beamed_extent (me);
      if (!range.is_empty ())
        return range.center ();
    }

  // On a beamed stem, this leaves the gap between two strokes to the
  // innermost beam, so that the strokes follow the slope of the beam.  The
  // stem lengths for the beam (Stem::calc_stem_info) keep the strokes clear
  // of the note head.
  Real end_y = (pure ? stem->pure_y_extent (stem, 0, INT_MAX)[dir]
                     : stem->extent (stem, Y_AXIS)[dir])
               - dir * std::max (beam_count, 1) * beam_translation
               - Stem::beam_end_corrective (stem);

  if (!beam && Stem::duration_log (stem) >= 3)
    {
      end_y -= dir * (Stem::duration_log (stem) - 2) * beam_translation;
      if (dir == UP)
        end_y -= dir * beam_translation * 0.5;
    }

  bool whole_note = Stem::duration_log (stem) <= 0;
  if (whole_note || std::isinf (end_y))
    {
      /* we shouldn't position relative to the end of the stem since the stem
         is invisible */
      Real ss = Staff_symbol_referencer::staff_space (me);
      std::vector<int> nhp = Stem::note_head_positions (stem);
      int strokes = from_scm (get_property (me, "flag-count"), 0);
      if (nhp.empty ())
        {
          me->warning (_ ("stem tremolo has no note heads"));
          end_y = 0.0;
        }
      else if (strokes > 0)
        {
          // The stencil is aligned on the stroke nearest the head (see
          // untranslated_stencil), so convert from the outermost stroke.
          end_y = stemless_stroke_position (me, dir)
                  - dir * (strokes - 1) * beam_translation;
        }
      else
        {
          Real note_head = (dir == UP ? nhp.back () : nhp[0]) * ss / 2;
          end_y = note_head + dir * 1.5;
        }
    }

  return end_y;
}

MAKE_SCHEME_CALLBACK (Stem_tremolo, print, "ly:stem-tremolo::print", 1);
SCM
Stem_tremolo::print (SCM grob)
{
  auto *const me = LY_ASSERT_SMOB (Grob, grob, 1);

  Stencil s = untranslated_stencil (
    me, from_scm<double> (get_property (me, "slope"), 0.25));
  return s.smobbed_copy ();
}

ADD_INTERFACE (Stem_tremolo,
               R"(
A beam slashing a stem to indicate a tremolo.  The property @code{shape} can be
@code{beam-like} or @code{rectangle}.
               )",

               /* properties */
               R"(
beam-thickness
beam-width
direction
flag-count
length-fraction
stem
shape
slope
style
               )");
