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
#include "font-interface.hh"
#include "international.hh"
#include "item.hh"
#include "lazy-skyline-pair.hh"
#include "lookup.hh"
#include "note-collision.hh"
#include "note-column.hh"
#include "output-def.hh"
#include "pointer-group-interface.hh"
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

/* The slope of BEAM, from its quantized positions.  The positions are in
   staff spaces, but the strokes are drawn with dy = slope * dx in absolute
   units (see raw_stencil), so convert dy to absolute units.  */
static Real
beam_slope (Spanner *beam)
{
  Real dy = 0;
  SCM s = get_property (beam, "quantized-positions");
  if (is_number_pair (s))
    dy = (-from_scm<double> (scm_car (s)) + from_scm<double> (scm_cdr (s)))
         * Staff_symbol_referencer::staff_space (beam);

  Grob *s2 = Beam::last_normal_stem (beam);
  Grob *s1 = Beam::first_normal_stem (beam);

  Grob *common = s1->common_refpoint (s2, X_AXIS);
  Real dx = s2->relative_coordinate (common, X_AXIS)
            - s1->relative_coordinate (common, X_AXIS);

  return dx != 0.0 ? dy / dx : 0;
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
    return to_scm (beam_slope (beam));
  else
    /* down stems with flags should have more sloped trems (helps avoid
       flag/stem collisions without making the stem very long) */
    return to_scm ((Stem::duration_log (stem) >= 3
                    && get_grob_direction (me) == DOWN && !beam)
                     ? 0.40
                     : 0.25);
}

/* The default of the details entry upflag-stroke-width.  */
static constexpr Real default_upflag_stroke_width = 2.0 / 3.0;

/* The details entry upflag-stroke-width: the width of the strokes on
   up-stems with flags, relative to that on down-stems with flags.  */
static Real
upflag_stroke_width (Grob *me)
{
  return from_scm<double> (ly_assoc_get (ly_symbol2scm ("upflag-stroke-width"),
                                         get_property (me, "details"),
                                         SCM_BOOL_F),
                           default_upflag_stroke_width);
}

/* Whether the stem is an up-stem with flags.  Up-stem flags in the
   Emmentaler font are tighter than down-stem flags, so the strokes there are
   narrower (see upflag_stroke_width) and rectangular.  */
static bool
is_upflag (Grob *me)
{
  Grob *stem = unsmob<Grob> (get_object (me, "stem"));
  return !Stem::get_beam (stem) && get_grob_direction (me) == UP
         && Stem::duration_log (stem) >= 3;
}

/* The factor by which the stroke width and the distances in the placement
   rules are scaled: length-fraction, as for stems and beams, so that cue
   notes (see CueVoice) and \magnifyMusic get smaller strokes.  */
static Real
stroke_scale (Grob *me)
{
  return from_scm<double> (get_property (me, "length-fraction"), 1.0);
}

/* The default stroke width, in staff spaces, with UPFLAG_WIDTH as the
   upflag-stroke-width.  */
static Real
default_stroke_width (Grob *me, Real upflag_width)
{
  Grob *stem = unsmob<Grob> (get_object (me, "stem"));
  Real width;
  if (Stem::get_beam (stem))
    width = 1.0;
  else
    width = is_upflag (me) ? 1.5 * upflag_width : 1.5;
  return width * stroke_scale (me);
}

/* The default stroke shape.  */
static SCM
default_stroke_shape (Grob *me)
{
  Grob *stem = unsmob<Grob> (get_object (me, "stem"));
  bool constant
    = scm_is_eq (get_property (me, "style"), ly_symbol2scm ("constant"));
  return ly_symbol2scm (!constant && (Stem::get_beam (stem) || is_upflag (me))
                          ? "rectangle"
                          : "beam-like");
}

MAKE_SCHEME_CALLBACK (Stem_tremolo, calc_width, "ly:stem-tremolo::calc-width",
                      1)
SCM
Stem_tremolo::calc_width (SCM smob)
{
  auto *const me = LY_ASSERT_SMOB (Grob, smob, 1);
  return to_scm (default_stroke_width (me, upflag_stroke_width (me)));
}

MAKE_SCHEME_CALLBACK (Stem_tremolo, calc_shape, "ly:stem-tremolo::calc-shape",
                      1)
SCM
Stem_tremolo::calc_shape (SCM smob)
{
  auto *const me = LY_ASSERT_SMOB (Grob, smob, 1);
  return default_stroke_shape (me);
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
Stem_tremolo::raw_stencil (Grob *me, Real slope, Direction dir,
                           bool default_upflag_width)
{
  Real ss = Staff_symbol_referencer::staff_space (me);
  Real thick = from_scm<double> (get_property (me, "beam-thickness"), 1);
  Real width = from_scm<double> (get_property (me, "beam-width"), 1);
  Real blot = me->layout ()->get_dimension (ly_symbol2scm ("blot-diameter"));
  SCM shape = get_property (me, "shape");
  if (!scm_is_symbol (shape))
    shape = ly_symbol2scm ("beam-like");
  // The strokes as drawn with the default upflag-stroke-width.  The width is
  // only replaced if it is the default for the actual setting (see
  // calc_width), not if beam-width has been overridden.
  if (default_upflag_width
      && width == default_stroke_width (me, upflag_stroke_width (me)))
    width = default_stroke_width (me, default_upflag_stroke_width);

  width *= ss;
  thick *= ss;

  Stencil a;
  // Without width there is nothing to draw, but the blot would still leave a
  // dot of the rectangle shape.  Keep the strokes' vertical extent, so that
  // the tremolo still takes up its space.
  if (width <= 0)
    a = Lookup::blank (
      Box (Interval (0, 0), Interval (-thick / 2, thick / 2)));
  else if (scm_is_eq (shape, ly_symbol2scm ("rectangle")))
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
   staff.  These distances are scaled by stroke_scale.  On a down-stem, the
   strokes also keep clear of the accidentals of the chord, even if the stem
   is not printed; whole notes and breves are exempt (see
   accidental_stroke_limit).  -DIR * infinity if there is no head.  */
static Real accidental_stroke_limit (Grob *me, Direction dir);

static Real
innermost_stroke_limit (Grob *me, Direction dir)
{
  Grob *stem = unsmob<Grob> (get_object (me, "stem"));
  auto *head = dynamic_cast<Item *> (Stem::extremal_heads (stem)[dir]);
  if (!head)
    return -dir * infinity_f;
  Real half_space = Staff_symbol_referencer::staff_space (stem) / 2;
  Real space = 2 * half_space * stroke_scale (me);
  int pos = Staff_symbol_referencer::get_rounded_position (head);
  Real limit = pos * half_space + dir * 1.5 * space;
  if (Grob *staff = Staff_symbol_referencer::get_staff_symbol (stem))
    for (Real ledger : Staff_symbol::ledger_positions (staff, pos, head))
      if (dir * (ledger - pos) >= 0)
        limit
          = dir * std::max (dir * limit, dir * ledger * half_space + space);
  return dir * std::max (dir * limit, dir * accidental_stroke_limit (me, dir));
}

/* Whether the slope of the strokes on a beamed stem follows that of the beam:
   true unless the slope is overridden or the style is constant.  If so, the
   slope depends on the position of the beam and must not be read before the
   beam is quanted.  */
static bool
slope_follows_beam (Grob *me)
{
  return !scm_is_number (
           me->internal_get_property_data (ly_symbol2scm ("slope")))
         && !scm_is_eq (get_property (me, "style"),
                        ly_symbol2scm ("constant"));
}

/* The nearest to the note head that the center of the innermost stroke may
   be so that the strokes keep clear of the accidentals of the chord.

   A down-stem is on the left of the note head, so the left half of each
   stroke reaches over the accidentals; an up-stem is on the right, and the
   strokes do not reach past the head.  The horizontal positions of the
   accidentals are not used: they are placed using the height of the stem
   (see Accidental_placement), which depends on the strokes.  So the strokes
   are kept below the lowest point of any accidental, as if they overlapped
   horizontally.  -DIR * infinity if there is nothing to avoid.  */
static Real
accidental_stroke_limit (Grob *me, Direction dir)
{
  Grob *stem = unsmob<Grob> (get_object (me, "stem"));
  if (dir != DOWN || Stem::duration_log (stem) <= 0
      || Stem::is_invisible (stem))
    return -dir * infinity_f;

  Real ss = Staff_symbol_referencer::staff_space (stem);
  Real lowest = infinity_f;
  for (Grob *head : extract_grob_array (stem, "note-heads"))
    if (Grob *acc = unsmob<Grob> (get_object (head, "accidental-grob")))
      {
        Interval ext = acc->extent (acc, Y_AXIS);
        if (!ext.is_empty ())
          lowest = std::min (
            lowest,
            Staff_symbol_referencer::get_position (head) * ss / 2 + ext[DOWN]);
      }
  if (std::isinf (lowest))
    return -dir * infinity_f;

  // Just enough for the strokes not to touch the accidentals at staff sizes
  // from 11 to 26 points, whose glyphs differ.
  Real padding = 0.05 * ss * stroke_scale (me);
  Real thickness
    = from_scm<double> (get_property (me, "beam-thickness"), 0.48) * ss;
  // Left of the stem, a stroke sloping down to the left is lower than at the
  // stem, and one sloping up to the left is higher.  On a beamed stem the
  // default slope follows the beam, which is not known yet; take it as
  // level.
  bool slope_known = !Stem::get_beam (stem) || !slope_follows_beam (me);
  Real rise = 0.0;
  if (slope_known)
    rise = std::max (
      0.0, -from_scm<double> (get_property (me, "slope"), 0.0)
             * from_scm<double> (get_property (me, "beam-width"), 0.0) * ss
             / 2);
  return lowest - padding - thickness / 2 - rise;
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

/* Whether the stem is fitted to the tremolo strokes: strokes on the stem of
   a half note or shorter, beamed or not.  */
bool
Stem_tremolo::fits_stem (Grob *me)
{
  Grob *stem = unsmob<Grob> (get_object (me, "stem"));
  if (!stem)
    return false;
  if (Stem::duration_log (stem) < 1)
    return false;
  if (!Stem::head_count (stem))
    return false;
  return from_scm (get_property (me, "flag-count"), 0) >= 1;
}

/* The distance from the stem end to the center of the outermost stroke that
   keeps the strokes just clear of the flag, measured between the outlines of
   the flag and the strokes.  (Keeping the gap between two strokes as well
   made the stems noticeably longer than needed.)  Zero if there is no flag
   or it does not overlap the strokes horizontally.  */
static Real
calc_flag_clearance (Grob *me)
{
  Grob *stem = unsmob<Grob> (get_object (me, "stem"));
  Grob *flag = unsmob<Grob> (get_object (stem, "flag"));
  // A beamed stem has no flag.  Return before looking at the strokes: their
  // slope comes from the beam, whose position depends on this calculation.
  if (!flag || unsmob<Grob> (get_object (stem, "beam")))
    return 0.0;
  Direction dir = get_grob_direction (stem);

  // The strokes, centered on the stem, with the outermost stroke at the stem
  // end.  With upflag-stroke-width set, up-stem strokes may be wider and
  // collide with the flag; measure the strokes drawn with its default
  // instead, so that the stem length and the stroke position do not change.
  Stencil strokes = Stem_tremolo::untranslated_stencil (
    me, from_scm<double> (get_property (me, "slope"), 0.25), true);
  Skyline_pair stroke_sky
    = skylines_from_stencil (strokes.smobbed_copy (), SCM_EOL, X_AXIS);
  Real blot = flag->layout ()->get_dimension (ly_symbol2scm ("blot-diameter"));
  Real flag_x = stem->extent (stem, X_AXIS)[RIGHT];

  auto clearance_for = [&] (Stencil const &flag_stencil) {
    if (flag_stencil.is_empty ())
      return 0.0;
    // Place the flag as Flag::calc_x_offset and Flag::calc_y_offset do,
    // relative to the stem end.
    Stencil placed_flag = flag_stencil;
    placed_flag.translate (Offset (flag_x, -dir * blot / 2));
    Skyline_pair flag_sky
      = skylines_from_stencil (placed_flag.smobbed_copy (), SCM_EOL, X_AXIS);
    // How far the strokes reach into the flag when they start at the stem
    // end.
    Real overlap = dir == UP ? stroke_sky[UP].distance (flag_sky[DOWN])
                             : flag_sky[UP].distance (stroke_sky[DOWN]);
    if (std::isinf (overlap))
      return 0.0;
    return std::max (0.0, overlap);
  };

  SCM style = get_property (flag, "style");
  std::string style_name
    = scm_is_symbol (style) ? ly_symbol2string (style) : "";
  Font_metric *font = Font_interface::get_default_font (flag);
  std::string dir_name = dir == UP ? "u" : "d";
  std::string log = std::to_string (Stem::duration_log (stem));

  // The glyph of a mensural flag depends on whether the stem ends on a staff
  // line (see Flag::glyph_name), which is what is being calculated.  Keep
  // clear of every variant.
  auto mensural_clearance = [&] () {
    Real clearance = 0.0;
    for (char const *variant : {"0", "1", "2"})
      clearance = std::max (clearance,
                            clearance_for (font->find_by_name (
                              "flags.mensural" + dir_name + variant + log)));
    return clearance;
  };

  if (style_name == "mensural")
    return mensural_clearance ();
  SCM callback = get_property_data (flag, "stencil");
  if (auto *flag_stencil = unsmob<const Stencil> (callback))
    return clearance_for (*flag_stencil);
  if (!ly_is_procedure (callback))
    return 0.0;
  // The default callbacks (C++ ly:flag::print, or its Scheme equivalent
  // default-flag) only depend on where the stem ends for mensural flags,
  // handled above, so they can be called (see the comments there).  Any
  // other callback may depend on it, as mensural-flag does, so it must not
  // be called while that is being calculated; measure the glyph it most
  // likely draws instead.
  SCM name = scm_procedure_name (callback);
  if (scm_is_eq (name, ly_symbol2scm ("ly:flag::print"))
      || scm_is_eq (name, ly_symbol2scm ("default-flag")))
    {
      if (auto *flag_stencil
          = unsmob<const Stencil> (get_property (flag, "stencil")))
        return clearance_for (*flag_stencil);
      return 0.0;
    }
  if (scm_is_eq (name, ly_symbol2scm ("mensural-flag")))
    return mensural_clearance ();
  return clearance_for (
    font->find_by_name ("flags." + style_name + dir_name + log));
}

/* Whether the strokes are a single stroke on a stem with flags.  If the
   stroke were placed as it would be on a beamed stem (see stroke_inset) it
   would be jammed into the flag; instead, it is placed as close to the note
   head as innermost_stroke_limit allows, with a gap to the flag (see
   flag_clearance).  Two or more strokes fill the free stem anyway: placed as
   they would be on a beamed stem, they are already at, or very nearly at,
   that limit.  */
static bool
single_stroke_under_flag (Grob *me)
{
  Grob *stem = unsmob<Grob> (get_object (me, "stem"));
  return Stem::duration_log (stem) >= 3
         && from_scm (get_property (me, "flag-count"), 0) == 1;
}

/* calc_flag_clearance, calculated once.  Later on, the flag's stencil
   callback may have been replaced by the stencil it printed, which would
   give a different result for some flags.  */
static Real
flag_clearance (Grob *me)
{
  SCM cached = get_property (me, "flag-clearance");
  Real clearance;
  if (scm_is_number (cached))
    clearance = from_scm<double> (cached);
  else
    {
      clearance = calc_flag_clearance (me);
      set_property (me, "flag-clearance", to_scm (clearance));
    }
  // A single stroke is moved towards the head, away from the flag, so that
  // it does not look jammed into it (see single_stroke_under_flag).
  if (clearance > 0 && single_stroke_under_flag (me))
    clearance
      += 0.25 * Staff_symbol_referencer::staff_space (me) * stroke_scale (me);
  return clearance;
}

/* The distance from the end of an unbeamed stem, before it is lengthened for
   the strokes, to the center of the outermost stroke: one staff space.  On a
   stem with flags, two or more strokes are placed as they would be on a
   beamed stem with as many beams as flags (see y_offset), so that they line
   up with the strokes of beamed notes; the stem is then lengthened to keep
   the flag clear of them (see fitted_stem_end).  A single stroke is placed
   from the note head instead (see single_stroke_under_flag).  */
static Real
stroke_inset (Grob *me)
{
  Grob *stem = unsmob<Grob> (get_object (me, "stem"));
  Real ss = Staff_symbol_referencer::staff_space (stem);
  int flags = Stem::duration_log (stem) - 2;
  if (flags <= 0)
    return ss * stroke_scale (me);
  // A flag starts at the stem end, as the outer edge of the outermost beam
  // would; the beam-like offset is measured from the center of that beam.
  Real thickness
    = from_scm<double> (get_property (me, "beam-thickness"), 0.48) * ss;
  return thickness / 2 + flags * Stem_tremolo::get_beam_translation (me);
}

/* Whether the strokes on a beamed stem have a slope that does not follow
   the beam: an overridden slope, or that of the constant style.  If so, set
   SLOPE to it, and HALF_WIDTH to half the width of the strokes, for the beam
   quanting to lengthen the stem where the strokes and the beam converge
   (see y_offset).  The default slope is not read: it depends on the beam.  */
bool
Stem_tremolo::beam_independent_slope (Grob *me, Real *slope, Real *half_width)
{
  Grob *stem = unsmob<Grob> (get_object (me, "stem"));
  if (!stem || !Stem::get_beam (stem) || !fits_stem (me))
    return false;
  if (slope_follows_beam (me))
    return false;
  *slope = from_scm<double> (get_property (me, "slope"), 0.0);
  *half_width = from_scm<double> (get_property (me, "beam-width"), 0.0)
                * Staff_symbol_referencer::staff_space (stem) / 2;
  return true;
}

/* How far strokes of slope STROKE_SLOPE and half width HALF_WIDTH must move
   towards the note head to keep the usual gap to a beam of slope
   BEAM_SLOPE, which narrows towards one end of the outermost stroke.  On
   the first (BEAM_EDGE = LEFT) or last (RIGHT) stem of the beam, that end
   may be beyond the beam, where it cannot meet it.  */
Real
Stem_tremolo::converging_extra (Real beam_slope, Real stroke_slope,
                                Real half_width, Direction stem_dir,
                                Direction beam_edge)
{
  Real diff = beam_slope - stroke_slope;
  if (diff == 0.0)
    return 0.0;
  // Below an up-stem's beam, the gap is (BEAM_SLOPE - STROKE_SLOPE) * x plus
  // a constant, so it narrows to the left if that is positive; above a
  // down-stem's beam, the opposite.
  Direction narrowing = (stem_dir * diff > 0) ? LEFT : RIGHT;
  if (beam_edge && narrowing == beam_edge)
    return 0.0;
  return std::abs (diff) * half_width;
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

/* The position Y of the outermost stroke on an unbeamed stem with direction
   DIR, moved away from the note head if the innermost stroke would not be
   clear of it (see innermost_stroke_limit); a single stroke under a flag is
   always placed at that limit (see single_stroke_under_flag).  Shared by
   the stem length (fitted_stem_end) and the stroke position (y_offset),
   which must agree.  */
static Real
clamp_outermost (Grob *me, Direction dir, Real y)
{
  Real limit
    = innermost_stroke_limit (me, dir) + dir * stroke_group_extent (me);
  if (single_stroke_under_flag (me))
    return limit;
  return dir * limit > dir * y ? limit : y;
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
  return clamp_outermost (me, dir, stem_end - dir * stroke_inset (me));
}

/* The stem end STEM_END, in staff-space-scaled units, lengthened if
   necessary so that it extends stroke_inset beyond the outermost stroke
   (see stroke_position), and so that any flag is clear of the strokes.  */
Real
Stem_tremolo::fitted_stem_end (Grob *me, Real stem_end)
{
  Grob *stem = unsmob<Grob> (get_object (me, "stem"));
  Direction dir = get_grob_direction (stem);
  Real required = stroke_position (me, stem_end)
                  + dir * std::max (stroke_inset (me), flag_clearance (me));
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
  Real length = 2.5 * ss * stroke_scale (me);
  Real head_y
    = head ? Staff_symbol_referencer::get_position (head) * half_space : 0.0;
  Real stem_end = head_y + dir * length;
  // As in Stem::internal_calc_stem_end_position.
  if (!from_scm<bool> (get_property (stem, "no-stem-extend"))
      && dir * stem_end < 0)
    stem_end = 0.0;

  Real y = stem_end - dir * ss * stroke_scale (me);
  Grob *staff = Staff_symbol_referencer::get_staff_symbol (stem);
  Interval lines = staff ? Staff_symbol::line_span (staff) : Interval ();
  if (!lines.is_empty ())
    y = further (y, lines.center () * half_space + dir * extent / 2);
  return further (y, innermost_stroke_limit (me, dir) + dir * extent);
}

Stencil
Stem_tremolo::untranslated_stencil (Grob *me, Real slope,
                                    bool default_upflag_width)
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
  return raw_stencil (me, slope, stencil_dir, default_upflag_width);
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

/* Whether STEM is not printed because its stencil is unset (as with \omit).
   The stencil is not evaluated: that would call Stem::print, which needs the
   final stem length.  */
static bool
stem_is_omitted (Grob *stem)
{
  SCM stencil = stem->internal_get_property_data (ly_symbol2scm ("stencil"));
  return scm_is_false (stencil) || scm_is_null (stencil);
}

Real
Stem_tremolo::y_offset (Grob *me, bool pure)
{
  Item *stem = unsmob<Item> (get_object (me, "stem"));
  if (!stem)
    return 0.0;

  Direction dir = get_grob_direction (me);
  Spanner *beam = Stem::get_beam (stem);
  // An unbeamed stem that is not printed (e.g., with \omit Stem, or on a
  // TabStaff) has no end in its extent, but it has one in its pure extent,
  // which ignores the stencil.  Decide it here, so that the pure and the
  // real offset agree: both treat it like a stemless note below.  (A beamed
  // stem has an end in both, where the beam is.)
  bool omitted = !beam && stem_is_omitted (stem);

  if (fits_stem (me) && !beam && !omitted)
    {
      Real half_space = Staff_symbol_referencer::staff_space (stem) / 2;
      Real fitted_end
        = Stem::internal_calc_stem_end_position (stem, false) * half_space;
      Real actual_end = (pure ? stem->pure_y_extent (stem, 0, INT_MAX)
                              : stem->extent (stem, Y_AXIS))[dir];
      // The stem was fitted to the strokes (Stem::internal_calc_stem_end_
      // position): place them as far out as the flag allows, but no closer
      // to the head than innermost_stroke_limit.  Where the stem was
      // lengthened for them, this is where they were fitted; where it was
      // extended to the middle line anyway, they keep clear of the flag
      // without lengthening it again.
      if (std::abs (fitted_end - actual_end) < 1e-3)
        {
          return clamp_outermost (
            me, dir,
            actual_end
              - dir * std::max (stroke_inset (me), flag_clearance (me)));
        }

      // The stem length was overridden, so the stem was not fitted to the
      // strokes.  Place them from the actual stem end, clear of any flag.
      if (!std::isinf (actual_end))
        return actual_end
               - dir * std::max (stroke_inset (me), flag_clearance (me));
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

  // Where the strokes do not run parallel to the beam (style constant, or
  // an overridden slope), the gap to the beam narrows towards one end of the
  // outermost stroke.  Move the strokes towards the head to keep the gap
  // there.  The beam quanting lengthens the stems for this (see
  // beam_independent_slope); in case it could not, move them only as far as
  // there is room above the head (innermost_stroke_limit).
  if (beam && !pure && !std::isinf (end_y))
    {
      Real ss = Staff_symbol_referencer::staff_space (stem);
      Real width
        = from_scm<double> (get_property (me, "beam-width"), 0.0) * ss;
      Real stroke_slope = from_scm<double> (get_property (me, "slope"), 0.0);
      Direction edge = (stem == Beam::first_normal_stem (beam))  ? LEFT
                       : (stem == Beam::last_normal_stem (beam)) ? RIGHT
                                                                 : CENTER;
      Real extra = converging_extra (beam_slope (beam), stroke_slope,
                                     width / 2, dir, edge);
      Real innermost = end_y - dir * stroke_group_extent (me);
      Real room = dir * (innermost - innermost_stroke_limit (me, dir));
      end_y -= dir * std::min (extra, std::max (room, 0.0));
    }

  bool whole_note = Stem::duration_log (stem) <= 0;
  if (whole_note || omitted || std::isinf (end_y))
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
          end_y = stemless_stroke_position (me, dir);
          // For a whole note, the stencil is aligned on the stroke nearest
          // the head (see untranslated_stencil), so convert from the
          // outermost stroke.  An invisible stem of a shorter note keeps
          // the alignment on the outermost stroke.
          if (whole_note)
            end_y -= dir * (strokes - 1) * beam_translation;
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

The following properties may be set in the @code{details} list.

@table @code
@item upflag-stroke-width
The width of the strokes on an up-stem with a flag, as a proportion of the
width on a down-stem with a flag.  The default, 2/3, makes them narrower, as
up-stem flags in the Emmentaler font are tighter than down-stem flags.  Wider
strokes may collide with the flag: the stem length and the position of the
strokes do not depend on this setting.  With@tie{}0, the strokes are not
printed, but their space is kept.  It has no effect if @code{beam-width} is
set.
@end table
               )",

               /* properties */
               R"(
beam-thickness
beam-width
details
direction
flag-clearance
flag-count
length-fraction
stem
shape
slope
style
               )");
