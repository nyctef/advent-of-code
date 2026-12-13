#[derive(Debug, Eq, PartialEq, Clone, Copy)]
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

    pub fn shift(&self, offset: i64) -> Range {
        Self::new(self.min + offset, self.max + offset)
    }

    pub fn mul(&self, factor: i64) -> Range {
        if factor < 0 {
            Self::new(self.max * factor + 1, self.min * factor + 1)
        } else {
            Self::new(self.min * factor, self.max * factor)
        }
    }

    pub fn union_to_one(&self, other: &Range) -> Range {
        Self::new(self.min.min(other.min), self.max.max(other.max))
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
