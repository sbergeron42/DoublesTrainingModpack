//! Fighters' hurtboxes computed from the game's own files, at any animation frame.
//!
//! **Where it comes from:** one file per fighter (`hurt/<fighter>.bin`), written on the PC from the game's files by the agent
//! repo's `.lab/partner/hurtfiles/gen_hurt.py`. A file holds:
//! - the fighter's active hurtboxes (`hit_data` in its `vl.prc`): each a bone, two end offsets on it and a radius;
//! - its size (`scale` in `fighter_param.prc`);
//! - the bones those hang on and their ancestors;
//! - those bones' local transforms at every stored frame of the animations a launched fighter plays.
//!
//! **How exact:** Switch 1, 13.0.5, 2026-11-12, against the hurtboxes the game holds. Mario, Fox, Bowser and Kirby, about 6,700
//! frames: to 0.0005 units out of hitlag, facing either way. The first frame of a new motion still shows the pose before it.
//! See the agent repo's docs/PARTNER_HURTBOX_FILES.md.
//!
//! **The maths:**
//! - between stored frames, translation and scale are interpolated linearly and rotation by normalised quaternion;
//! - a bone's world matrix is its local matrix times its parent's (row vectors, translation in the last row, as the game's files
//!   store them);
//! - a capsule's end is its offset through its bone's matrix;
//! - the planner's plane is (facing × z, y), times the fighter's size.

use crate::plan::Capsule;

/// The files built in: the four fighters checked on the Switch.
const FILES: [&[u8]; 4] = [
    include_bytes!("../hurt/mario.bin"),
    include_bytes!("../hurt/kirby.bin"),
    include_bytes!("../hurt/fox.bin"),
    include_bytes!("../hurt/koopa.bin"),
];

const FLOATS_PER_BONE: usize = 10;

#[derive(Clone, Debug, PartialEq)]
pub struct HurtBox {
    pub bone: usize,
    /// Its part: its index in the fighter's vl.prc hit_data, and so in its hit module (None in a file written before 2026-11-15).
    pub part: Option<usize>,
    pub a: [f32; 3],
    pub b: [f32; 3],
    pub r: f32,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Animation {
    pub motion: u64,
    pub frames: usize,
    /// Per frame, per bone: translation (3), rotation (x, y, z, w), scale (3).
    pub data: Vec<f32>,
}

#[derive(Clone, Debug, PartialEq)]
pub struct FighterHurt {
    pub kind: i32,
    pub scale: f32,
    /// Each bone's parent, which always comes before it; -1 for the root.
    pub parents: Vec<i16>,
    pub boxes: Vec<HurtBox>,
    pub animations: Vec<Animation>,
    /// Its jostle box's bones (vl.prc jostle_map_coll_data: a bone and an offset on it), and jostle_front and jostle_back
    /// (fighter_param.prc), from a version 2 file; empty in a version 1 file.
    pub jostle_points: Vec<(usize, [f32; 3])>,
    pub jostle_front: f32,
    pub jostle_back: f32,
}

struct Reader<'a> {
    data: &'a [u8],
    at: usize,
}

impl<'a> Reader<'a> {
    fn take<const N: usize>(&mut self) -> Option<[u8; N]> {
        let bytes = self.data.get(self.at..self.at + N)?;
        self.at += N;
        bytes.try_into().ok()
    }
    fn u16(&mut self) -> Option<u16> {
        self.take().map(u16::from_le_bytes)
    }
    fn i16(&mut self) -> Option<i16> {
        self.take().map(i16::from_le_bytes)
    }
    fn u64(&mut self) -> Option<u64> {
        self.take().map(u64::from_le_bytes)
    }
    fn f32(&mut self) -> Option<f32> {
        self.take().map(f32::from_le_bytes)
    }
    fn f32s<const N: usize>(&mut self) -> Option<[f32; N]> {
        let mut out = [0.0; N];
        for v in out.iter_mut() {
            *v = self.f32()?;
        }
        Some(out)
    }
}

impl FighterHurt {
    /// Reads a file. None if it isn't one, or is cut short.
    pub fn parse(data: &[u8]) -> Option<FighterHurt> {
        let mut r = Reader { data, at: 0 };
        if &r.take::<4>()? != b"HURT" {
            return None;
        }
        let version = r.u16()?;
        if !(1..=2).contains(&version) {
            return None;
        }
        let kind = r.i16()? as i32;
        let scale = r.f32()?;
        let (bones, boxes, animations) = (r.u16()? as usize, r.u16()? as usize, r.u16()? as usize);
        r.u16()?;
        let mut parents = Vec::with_capacity(bones);
        for i in 0..bones {
            let p = r.i16()?;
            if p >= i as i16 {
                return None; // a parent must come first
            }
            parents.push(p);
        }
        let mut out_boxes = Vec::with_capacity(boxes);
        for _ in 0..boxes {
            let bone = r.u16()? as usize;
            let part = r.u16()? as usize;
            let [ax, ay, az, bx, by, bz, radius] = r.f32s::<7>()?;
            if bone >= bones {
                return None;
            }
            out_boxes.push(HurtBox { bone, part: part.checked_sub(1), a: [ax, ay, az], b: [bx, by, bz], r: radius });
        }
        let mut out_anims = Vec::with_capacity(animations);
        for _ in 0..animations {
            let motion = r.u64()?;
            let frames = r.u16()? as usize;
            r.u16()?;
            let n = frames * bones * FLOATS_PER_BONE;
            let mut data = Vec::with_capacity(n);
            for _ in 0..n {
                data.push(r.f32()?);
            }
            out_anims.push(Animation { motion, frames, data });
        }
        let (mut jostle_points, mut jostle_front, mut jostle_back) = (Vec::new(), 0.0, 0.0);
        if version >= 2 {
            let n = r.u16()? as usize;
            r.u16()?;
            for _ in 0..n {
                let bone = r.u16()? as usize;
                r.u16()?;
                if bone >= bones {
                    return None;
                }
                jostle_points.push((bone, r.f32s::<3>()?));
            }
            jostle_front = r.f32()?;
            jostle_back = r.f32()?;
        }
        Some(FighterHurt { kind, scale, parents, boxes: out_boxes, animations: out_anims, jostle_points, jostle_front, jostle_back })
    }

    /// The built-in file for this fighter kind, if there is one.
    pub fn built_in(kind: i32) -> Option<FighterHurt> {
        FILES.iter().filter_map(|f| FighterHurt::parse(f)).find(|f| f.kind == kind)
    }

    pub fn animation(&self, motion: u64) -> Option<&Animation> {
        self.animations.iter().find(|a| a.motion == motion)
    }

    /// The hurtboxes in `motion` at animation frame `frame` (stored frames are whole; between them it's interpolated), relative
    /// to the fighter's position, for facing `lr` and an extra size `size` (the game's own, 1 unless something has grown or shrunk
    /// it). False, with `out` empty, if the motion isn't in the file or the frame is past its end.
    pub fn capsules(&self, motion: u64, frame: f32, lr: f32, size: f32, out: &mut Vec<Capsule>) -> bool {
        self.pose(motion, frame, lr, size, out, None, 0)
    }

    /// `capsules`, and the fighter's jostle box at that frame into `jostle` (if asked for, and the file has it): (left, right,
    /// bottom, top) from its position in the world, the box around its jostle bones widened by jostle_front ahead and jostle_back
    /// behind (13.0.5 `FUN_71006b4e80`, the push between fighters: `plan::Jostle`).
    /// `off`: parts (bit n for part n) the game has made unhittable (status off, intangible or invincible), left out of `out`.
    pub fn pose(&self, motion: u64, frame: f32, lr: f32, size: f32, out: &mut Vec<Capsule>, jostle: Option<&mut Option<[f32; 4]>>,
                off: u64) -> bool {
        out.clear();
        let Some(anim) = self.animation(motion) else { return false };
        if !(0.0..=(anim.frames - 1) as f32).contains(&frame) {
            return false;
        }
        let i = frame.floor() as usize;
        let j = (i + 1).min(anim.frames - 1);
        let t = frame - i as f32;
        let bones = self.parents.len();
        let mut world: Vec<[[f32; 4]; 4]> = Vec::with_capacity(bones);
        for b in 0..bones {
            let at = |k: usize| &anim.data[(k * bones + b) * FLOATS_PER_BONE..(k * bones + b + 1) * FLOATS_PER_BONE];
            let local = local_matrix(at(i), at(j), t);
            let m = match self.parents[b] {
                p if p >= 0 => mul(&local, &world[p as usize]),
                _ => local,
            };
            world.push(m);
        }
        let s = self.scale * size;
        for hb in &self.boxes {
            if hb.part.map_or(false, |p| p < 64 && off & (1 << p) != 0) {
                continue;
            }
            let (a, b) = (point(&hb.a, &world[hb.bone]), point(&hb.b, &world[hb.bone]));
            // The world's depth is minus the model's x, facing either way (Switch 1, 2026-11-14: to 0.0001 against the hit module's
            // own capsules, facing left and right).
            out.push(Capsule { ax: lr * a[2] * s, ay: a[1] * s, bx: lr * b[2] * s, by: b[1] * s, r: hb.r * s * bone_scale(&world[hb.bone]), az: -a[0] * s, bz: -b[0] * s });
        }
        if let Some(j) = jostle {
            *j = None;
            if !self.jostle_points.is_empty() {
                let (mut x0, mut x1, mut y0, mut y1) = (f32::MAX, f32::MIN, f32::MAX, f32::MIN);
                for (bone, offset) in &self.jostle_points {
                    let p = point(offset, &world[*bone]);
                    let (x, y) = (lr * p[2] * s, p[1] * s);
                    x0 = x0.min(x);
                    x1 = x1.max(x);
                    y0 = y0.min(y);
                    y1 = y1.max(y);
                }
                // The collision box: the bones' box, but never less than JOSTLE_MIN_HALF either side of the position, from the position
                // up to the bones' top (against the game's own boxes on the box, 2026-11-15); then jostle_front ahead, jostle_back behind.
                let half = crate::plan::JOSTLE_MIN_HALF * size;
                let (x0, x1) = (x0.min(-half), x1.max(half));
                let _ = y0;
                let (ahead, behind) = (self.jostle_front * size, self.jostle_back * size);
                let (left, right) = if lr > 0.0 { (behind, ahead) } else { (ahead, behind) };
                *j = Some([x0 - left, x1 + right, 0.0, y1]);
            }
        }
        true
    }
}

/// A bone's local matrix between two stored frames, `t` of the way from the first.
fn local_matrix(a: &[f32], b: &[f32], t: f32) -> [[f32; 4]; 4] {
    let lerp = |k: usize| a[k] + (b[k] - a[k]) * t;
    let (tx, ty, tz) = (lerp(0), lerp(1), lerp(2));
    let (sx, sy, sz) = (lerp(7), lerp(8), lerp(9));
    // Rotation: normalised linear interpolation, the shorter way round.
    let dot: f32 = (3..7).map(|k| a[k] * b[k]).sum();
    let sign = if dot < 0.0 { -1.0 } else { 1.0 };
    let mut q = [0.0f32; 4];
    for k in 0..4 {
        q[k] = a[3 + k] + (sign * b[3 + k] - a[3 + k]) * t;
    }
    let n = (q.iter().map(|v| v * v).sum::<f32>()).sqrt();
    let [x, y, z, w] = [q[0] / n, q[1] / n, q[2] / n, q[3] / n];
    // Row-vector rotation, each row scaled: scale, then rotate, then translate.
    let r = [
        [1.0 - 2.0 * (y * y + z * z), 2.0 * (x * y + z * w), 2.0 * (x * z - y * w)],
        [2.0 * (x * y - z * w), 1.0 - 2.0 * (x * x + z * z), 2.0 * (y * z + x * w)],
        [2.0 * (x * z + y * w), 2.0 * (y * z - x * w), 1.0 - 2.0 * (x * x + y * y)],
    ];
    let s = [sx, sy, sz];
    let mut m = [[0.0f32; 4]; 4];
    for row in 0..3 {
        for col in 0..3 {
            m[row][col] = r[row][col] * s[row];
        }
    }
    m[3] = [tx, ty, tz, 1.0];
    m
}

fn mul(a: &[[f32; 4]; 4], b: &[[f32; 4]; 4]) -> [[f32; 4]; 4] {
    let mut m = [[0.0f32; 4]; 4];
    for r in 0..4 {
        for c in 0..4 {
            m[r][c] = (0..4).map(|k| a[r][k] * b[k][c]).sum();
        }
    }
    m
}

/// A bone's scale in the world: the smallest of its three axes' lengths. The game sizes a hurtbox by its bone's scale (13.0.5: the
/// shape's +0x100, its bone's axis lengths, times the radius); a uniform scale is exact, and a non-uniform one gives a radius that
/// depends on direction, between the smallest and largest (`collision_shape_test_nonuniform`), so the smallest never overstates
/// it. Launch animations scale some bones: Ivysaur's part 7 down to 0.71, legs up to 1.33 (2026-11-15).
fn bone_scale(m: &[[f32; 4]; 4]) -> f32 {
    (0..3).map(|r| (m[r][0] * m[r][0] + m[r][1] * m[r][1] + m[r][2] * m[r][2]).sqrt()).fold(f32::MAX, f32::min)
}

fn point(p: &[f32; 3], m: &[[f32; 4]; 4]) -> [f32; 3] {
    let mut out = [0.0f32; 3];
    for c in 0..3 {
        out[c] = p[0] * m[0][c] + p[1] * m[1][c] + p[2] * m[2][c] + m[3][c];
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_built_in_files_read() {
        for (kind, boxes) in [(0, 10), (6, 7), (7, 13), (15, 11)] {
            let f = FighterHurt::built_in(kind).expect("a file for this kind");
            assert_eq!(f.boxes.len(), boxes, "kind {kind}");
            assert_eq!(f.animations.len(), 11, "kind {kind}");
        }
        assert!(FighterHurt::built_in(17).is_none());
    }

    #[test]
    fn frames_outside_the_animation_give_nothing() {
        let f = FighterHurt::built_in(0).unwrap();
        let mut out = Vec::new();
        let n = hash40("damage_fly_n");
        assert!(f.capsules(n, 0.0, 1.0, 1.0, &mut out) && out.len() == 10);
        assert!(!f.capsules(n, -0.1, 1.0, 1.0, &mut out) && out.is_empty());
        assert!(!f.capsules(n, 1000.0, 1.0, 1.0, &mut out));
        assert!(!f.capsules(hash40("wait"), 0.0, 1.0, 1.0, &mut out));
    }

    pub(crate) fn hash40(s: &str) -> u64 {
        // CRC-32 (IEEE), and the length above it.
        let mut crc = 0xffff_ffffu32;
        for &byte in s.as_bytes() {
            crc ^= byte as u32;
            for _ in 0..8 {
                crc = if crc & 1 != 0 { (crc >> 1) ^ 0xedb8_8320 } else { crc >> 1 };
            }
        }
        ((s.len() as u64) << 32) | (!crc) as u64
    }
}
