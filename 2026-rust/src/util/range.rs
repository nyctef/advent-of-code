use std::fmt::Debug;

#[derive(Eq, PartialEq, Clone, Copy, Hash)]
pub struct Range {
    min: i64, // inclusive
    max: i64, // exclusive
}

impl Range {
    pub fn new(min: i64, max: i64) -> Self {
        assert!(min <= max);
        Self { min, max }
    }

    pub fn empty_zero() -> Self {
        Self::new(0, 0)
    }

    pub fn single(x: i64) -> Self {
        Self::new(x, x + 1)
    }

    pub fn full() -> Self {
        Self::new(i64::MIN, i64::MAX)
    }

    pub fn min(&self) -> i64 {
        self.min
    }

    pub fn max(&self) -> i64 {
        self.max
    }

    pub fn width(&self) -> usize {
        (self.max - self.min) as usize
    }

    pub fn is_empty(&self) -> bool {
        self.min == self.max
    }

    /// trim off any part of the range which is `right` or more (`right` value is exclusive)
    pub fn trim_right_ex(&self, right: i64) -> Range {
        Self::new(self.min.min(right), self.max.min(right))
    }

    /// trim off any part of the range which is more than `right` (`right` value stays inclusive)
    pub fn trim_right_in(&self, right: i64) -> Range {
        if right < self.min {
            // range is now empty
            Self::new(right, right)
        } else {
            Self::new(self.min, self.max.min(right + 1))
        }
    }

    pub fn trim_left_ex(&self, left: i64) -> Range {
        if left >= self.max {
            Self::new(left, left)
        } else {
            Self::new(self.min.max(left + 1), self.max)
        }
    }

    pub fn trim_left_in(&self, left: i64) -> Range {
        Self::new(self.min.max(left), self.max.max(left))
    }

    pub fn clip_with(&self, clip: Range) -> Range {
        self.trim_left_in(clip.min).trim_right_ex(clip.max)
    }

    pub fn shift(&self, offset: i64) -> Range {
        // TODO: is saturating the correct behavior here?
        // assuming that i64::min/max is basically being treated as infinity
        Self::new(
            self.min.saturating_add(offset),
            self.max.saturating_add(offset),
        )
    }

    pub fn mul(&self, factor: i64) -> Range {
        if factor < 0 {
            // note this only works because this is a range on integers;
            // for real numbers we'd need to be able to track that
            // this is now a half-open range in the other direction: (x, y]
            Self::new(self.max * factor + 1, self.min * factor + 1)
        } else {
            Self::new(self.min * factor, self.max * factor)
        }
    }

    pub fn expand(&self, shift: i64) -> Range {
        Self::new(self.min - shift, self.max + shift)
    }

    pub fn union_to_one(&self, other: &Range) -> Range {
        Self::new(self.min.min(other.min), self.max.max(other.max))
    }

    pub fn contains(&self, x: i64) -> bool {
        x >= self.min && x < self.max
    }

    /// if `other` is a subset of `self`
    pub fn contains_range(&self, other: &Range) -> bool {
        other.min >= self.min && other.max <= self.max
    }

    pub fn split_to_right_at(&self, x: i64) -> (Option<Range>, Option<Range>) {
        if x >= self.max {
            (Some(*self), None)
        } else if x < self.min {
            (None, Some(*self))
        } else {
            (Some(self.trim_right_ex(x)), Some(self.trim_left_in(x)))
        }
    }

    /// returns: leftover of smaller range, overlapping part, leftover of larger range
    pub fn overlap_and_tails(
        mut r1: Range,
        mut r2: Range,
    ) -> (Option<Range>, Option<Range>, Option<Range>) {
        if r2.min < r1.min {
            (r1, r2) = (r2, r1)
        }

        // not overlapping
        if r2.min >= r1.max {
            return (Some(r1), None, Some(r2));
        }

        let far_min = r1.min.min(r2.min);
        let near_min = r1.min.max(r2.min);

        let low = if near_min > far_min {
            Some(Range::new(far_min, near_min))
        } else {
            None
        };

        let far_max = r1.max.max(r2.max);
        let near_max = r1.max.min(r2.max);

        let high = if far_max > near_max {
            Some(Range::new(near_max, far_max))
        } else {
            None
        };

        let med = if near_max > near_min {
            Some(Range::new(near_min, near_max))
        } else {
            None
        };

        // let (mut med, high) = r2.split_to_right_at(r1.max);
        // let (low, mut med2) = r1.split_to_right_at(r2.min);

        // // normalize empty ranges to None
        // // TODO: should probably do this for low and high as well
        // if med.is_some_and(|m| m.is_empty()) {
        //     med = None;
        // }
        // if med2.is_some_and(|m| m.is_empty()) {
        //     med2 = None;
        // }

        // if med != med2 {
        //     eprintln!("overlapping {r1:?} with {r2:?}");
        //     eprintln!("got: low {low:?} med {med:?} med2 {med2:?} high {high:?}");
        //     panic!("{med:?} == {med2:?}")
        // }

        (low, med, high)
    }
}

impl Debug for Range {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "range[{},{})", self.min, self.max)
    }
}

#[test]
fn test_trim() {
    // chopping off half the range to the right
    assert_eq!(Range::new(0, 10).trim_right_ex(5), Range::new(0, 5));
    // chopping off the entire range results in an empty range
    assert_eq!(Range::new(0, 10).trim_right_ex(0), Range::new(0, 0));
    assert_eq!(Range::new(0, 10).trim_right_ex(-1), Range::new(-1, -1));

    assert_eq!(Range::new(0, 10).trim_right_in(5), Range::new(0, 6));
    assert_eq!(Range::new(0, 10).trim_right_in(0), Range::new(0, 1));
    assert_eq!(Range::new(0, 10).trim_right_in(-1), Range::new(-1, -1));

    assert_eq!(Range::new(0, 10).trim_left_ex(5), Range::new(6, 10));
    assert_eq!(Range::new(0, 10).trim_left_ex(9), Range::new(10, 10));
    assert_eq!(Range::new(0, 10).trim_left_ex(11), Range::new(11, 11));

    assert_eq!(Range::new(0, 10).trim_left_in(5), Range::new(5, 10));
    assert_eq!(Range::new(0, 10).trim_left_in(9), Range::new(9, 10));
    assert_eq!(Range::new(0, 10).trim_left_in(10), Range::new(10, 10));
    assert_eq!(Range::new(0, 10).trim_left_in(11), Range::new(11, 11));

    assert_eq!(
        Range::new(0, 10).clip_with(Range::new(-3, 4)),
        Range::new(0, 4)
    );
}

#[test]
fn test_transforms() {
    assert_eq!(Range::new(0, 10).shift(3), Range::new(3, 13));

    assert_eq!(Range::new(0, 10).mul(-1), Range::new(-9, 1));
    assert_eq!(Range::single(3).mul(-1), Range::single(-3));

    assert_eq!(Range::new(0, 3).mul(3), Range::new(0, 9));
    assert_eq!(Range::new(1, 3).mul(3), Range::new(3, 9));
}

#[test]
fn test_union() {
    assert_eq!(
        Range::new(0, 3).union_to_one(&Range::new(6, 10)),
        Range::new(0, 10)
    );
}

#[test]
fn test_contains() {
    assert_eq!(Range::new(0, 2).contains(-1), false);
    assert_eq!(Range::new(0, 2).contains(0), true);
    assert_eq!(Range::new(0, 2).contains(1), true);
    assert_eq!(Range::new(0, 2).contains(2), false);

    assert_eq!(Range::new(0, 2).contains_range(&Range::new(0, 2)), true);
    assert_eq!(Range::new(0, 2).contains_range(&Range::new(0, 3)), false);
    assert_eq!(Range::new(0, 2).contains_range(&Range::new(0, 1)), true);
}

#[test]
fn test_split() {
    assert_eq!(
        Range::new(0, 10).split_to_right_at(5),
        (Some(Range::new(0, 5)), Some(Range::new(5, 10)))
    );
    assert_eq!(
        Range::new(0, 10).split_to_right_at(9),
        (Some(Range::new(0, 9)), Some(Range::new(9, 10)))
    );
    assert_eq!(
        Range::new(0, 10).split_to_right_at(10),
        (Some(Range::new(0, 10)), None)
    );
    assert_eq!(
        Range::new(0, 10).split_to_right_at(-1),
        (None, Some(Range::new(0, 10)))
    );
}

#[test]
fn test_overlap_and_tails() {
    // overlapping with a margin
    assert_eq!(
        Range::overlap_and_tails(Range::new(0, 10), Range::new(5, 15)),
        (
            Some(Range::new(0, 5)),
            Some(Range::new(5, 10)),
            Some(Range::new(10, 15))
        )
    );

    // overlapping at one value
    assert_eq!(
        Range::overlap_and_tails(Range::new(0, 12), Range::new(11, 15)),
        (
            Some(Range::new(0, 11)),
            Some(Range::new(11, 12)),
            Some(Range::new(12, 15))
        )
    );

    // not overlapping with a margin
    assert_eq!(
        Range::overlap_and_tails(Range::new(0, 10), Range::new(15, 20)),
        (Some(Range::new(0, 10)), None, Some(Range::new(15, 20)))
    );

    // touching but not overlapping
    assert_eq!(
        Range::overlap_and_tails(Range::new(0, 10), Range::new(10, 15)),
        (Some(Range::new(0, 10)), None, Some(Range::new(10, 15)))
    );

    // one is contained in the other
    assert_eq!(
        Range::overlap_and_tails(Range::new(0, 10), Range::new(4, 5)),
        (
            Some(Range::new(0, 4)),
            Some(Range::new(4, 5)),
            Some(Range::new(5, 10))
        )
    );
}
