use skia_safe::{Point, RRect, Rect};

pub type CornerRadius = Point;
pub type Corners = [CornerRadius; 4];

pub fn make_corners(raw_corners: (f32, f32, f32, f32)) -> Option<Corners> {
    let (r1, r2, r3, r4) = raw_corners;
    let are_straight_corners = r1.abs() <= f32::EPSILON
        && r2.abs() <= f32::EPSILON
        && r3.abs() <= f32::EPSILON
        && r4.abs() <= f32::EPSILON;

    if are_straight_corners {
        None
    } else {
        Some([
            (r1, r1).into(),
            (r2, r2).into(),
            (r3, r3).into(),
            (r4, r4).into(),
        ])
    }
}

pub fn scale_corners(corners: &mut Corners, value: f32) {
    corners[0].x *= value;
    corners[0].y *= value;
    corners[1].x *= value;
    corners[1].y *= value;
    corners[2].x *= value;
    corners[2].y *= value;
    corners[3].x *= value;
    corners[3].y *= value;
}

/// The radii of each side of an rrect, as indices into `radii_values`
/// (the x and y of each corner in Skia's order: top-left, top-right,
/// bottom-right, bottom-left), and whether the side runs along the width.
const SIDES: [(usize, usize, bool); 4] = [(0, 2, true), (3, 5, false), (4, 6, true), (7, 1, false)];

fn radii_values(corners: &Corners) -> [f32; 8] {
    let mut values = [0.0; 8];
    for (i, corner) in corners.iter().enumerate() {
        values[2 * i] = corner.x;
        values[2 * i + 1] = corner.y;
    }
    values
}

/// The rrect a shape draws with `corners` on `rect`. Skia scales radii
/// that overlap down together, then trims one radius of a pair that
/// still overflows its side by a rounding error. That leaves equal
/// corners unequal, so Skia takes the rrect as complex and strokes it
/// another way: a stroke thinner than a pixel gets about a third of its
/// ink. Whether a pair overflows depends on how the sides of `rect`
/// round, so on where the shape sits (board-space coordinates are small
/// and keep bits that page ones lose). Here radii equal before the fit
/// stay equal: each takes the smallest value Skia gave them, lowered an
/// ulp at a time until every side holds its pair. A radius Skia drops,
/// as it drops both radii of a corner when one is zero, stays dropped
/// and leaves the others alone.
pub fn fitted_rrect(rect: Rect, corners: &Corners) -> RRect {
    let rrect = RRect::new_rect_radii(rect, corners);
    let wanted = radii_values(corners);
    let fitted = radii_values(rrect.radii_ref());
    let mut radii = fitted;
    for (i, radius) in radii.iter_mut().enumerate() {
        for (j, value) in fitted.iter().enumerate() {
            if wanted[i] == wanted[j] && *value > 0.0 && *value < *radius {
                *radius = *value;
            }
        }
    }
    if radii == fitted {
        return rrect;
    }

    // Skia fits again unless each pair fits its side exactly.
    let sorted = rect.sorted();
    let width = f64::from(sorted.right) - f64::from(sorted.left);
    let height = f64::from(sorted.bottom) - f64::from(sorted.top);
    for _ in 0..64 {
        let overflow = SIDES.iter().find(|(a, b, along_width)| {
            let side = if *along_width { width } else { height };
            f64::from(radii[*a]) + f64::from(radii[*b]) > side
        });
        let Some((a, b, _)) = overflow else {
            break;
        };
        let larger = wanted[if radii[*a] >= radii[*b] { *a } else { *b }];
        for (radius, value) in radii.iter_mut().zip(wanted) {
            if value == larger && *radius > 0.0 {
                *radius = radius.next_down().max(0.0);
            }
        }
    }

    let corners: Corners = std::array::from_fn(|i| Point::new(radii[2 * i], radii[2 * i + 1]));
    RRect::new_rect_radii(rect, &corners)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn uniform(radius: f32) -> Corners {
        make_corners((radius, radius, radius, radius)).unwrap()
    }

    fn fits(rrect: &RRect) -> bool {
        let rect = rrect.rect();
        let width = f64::from(rect.right) - f64::from(rect.left);
        let height = f64::from(rect.bottom) - f64::from(rect.top);
        let r = radii_values(rrect.radii_ref());
        SIDES.iter().all(|(a, b, along_width)| {
            f64::from(r[*a]) + f64::from(r[*b]) <= if *along_width { width } else { height }
        })
    }

    #[test]
    fn a_pill_in_board_space_keeps_its_corners_equal() {
        // A pill of the mem_benchmark file, as its board stores it.
        let rect = Rect::from_ltrb(275.99985, 4.000338, 399.99982, 35.999634);
        let corners = uniform(999.0);
        // Skia alone trims one radius of each vertical pair.
        assert!(RRect::new_rect_radii(rect, &corners).is_complex());

        let rrect = fitted_rrect(rect, &corners);
        assert!(rrect.is_simple());
        let radius = rrect.radii_ref()[0];
        assert_eq!(radius.x, radius.y);
        assert!(f64::from(radius.y) * 2.0 <= f64::from(rect.bottom) - f64::from(rect.top));
        assert!(radius.y > 15.9996);
    }

    #[test]
    fn a_fit_skia_keeps_equal_is_left_as_skia_gives_it() {
        // The same pill on the page.
        let rect = Rect::from_ltrb(2542.0, 5682.0015, 2666.0, 5714.001);
        let corners = uniform(999.0);
        let skia = RRect::new_rect_radii(rect, &corners);
        assert!(skia.is_simple());
        assert_eq!(fitted_rrect(rect, &corners), skia);

        let small = Rect::from_xywh(10.0, 20.0, 30.0, 40.0);
        assert_eq!(
            fitted_rrect(small, &uniform(4.0)),
            RRect::new_rect_radii(small, &uniform(4.0))
        );
    }

    #[test]
    fn unequal_corners_keep_their_order_and_fit() {
        let rect = Rect::from_ltrb(275.99985, 4.000338, 399.99982, 35.999634);
        let corners = make_corners((999.0, 999.0, 2.0, 2.0)).unwrap();
        let rrect = fitted_rrect(rect, &corners);
        let radii = rrect.radii_ref();
        assert_eq!(radii[0], radii[1]);
        assert_eq!(radii[2], radii[3]);
        assert!(radii[2].x < radii[0].x);
        assert!(fits(&rrect));
    }

    #[test]
    fn a_corner_skia_drops_leaves_the_others_alone() {
        // The inner radii of a band of per-side strokes: the left side is
        // wide enough to take the x radii of the left corners to zero.
        let rect = Rect::from_ltrb(275.99985, 4.000338, 399.99982, 35.999634);
        let corners = [
            Point::new(0.0, 999.0),
            Point::new(999.0, 999.0),
            Point::new(999.0, 999.0),
            Point::new(0.0, 999.0),
        ];
        let rrect = fitted_rrect(rect, &corners);
        let radii = rrect.radii_ref();
        assert_eq!(radii[0], Point::new(0.0, 0.0));
        assert_eq!(radii[3], Point::new(0.0, 0.0));
        assert!(radii[1].x > 15.0);
        assert_eq!(radii[1], radii[2]);
        assert_eq!(radii[1].x, radii[1].y);
        assert!(fits(&rrect));
    }

    #[test]
    fn every_pill_height_fits_with_equal_corners() {
        for i in 0..2000 {
            let top = 0.37 + i as f32 * 0.013;
            let rect = Rect::from_ltrb(3.3, top, 103.7, top + 7.0 + i as f32 * 0.0171);
            let rrect = fitted_rrect(rect, &uniform(999.0));
            assert!(rrect.is_simple(), "rect {rect:?}");
            assert!(fits(&rrect), "rect {rect:?}");
        }
    }
}
