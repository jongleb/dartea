const $$MJS$v2 = (x, y) => {
    return new Float64Array([x, y]);
};

const $$MJS$v2getX = (a) => {
    return a[0];
};

const $$MJS$v2getY = (a) => {
    return a[1];
};

const $$MJS$v2setX = (x, a) => {
    return new Float64Array([x, a[1]]);
};

const $$MJS$v2setY = (y, a) => {
    return new Float64Array([a[0], y]);
};

const $$MJS$v2toRecord = (a) => {
    return { x: a[0], y: a[1] };
};

const $$MJS$v2fromRecord = (r) => {
    return new Float64Array([r.x, r.y]);
};

const $$MJS$v2add = (a, b) => {
    let r = new Float64Array(2);
    r[0] = a[0] + b[0];
    r[1] = a[1] + b[1];
    return r;
};

const $$MJS$v2sub = (a, b) => {
    let r = new Float64Array(2);
    r[0] = a[0] - b[0];
    r[1] = a[1] - b[1];
    return r;
};

const $$MJS$v2negate = (a) => {
    let r = new Float64Array(2);
    r[0] = -a[0];
    r[1] = -a[1];
    return r;
};

const $$MJS$v2direction = (a, b) => {
    let r = new Float64Array(2);
    r[0] = a[0] - b[0];
    r[1] = a[1] - b[1];
    let im = 1.0 / $$v2lengthLocal(r);
    r[0] = r[0] * im;
    r[1] = r[1] * im;
    return r;
};

const $$v2lengthLocal = (a) => {
    return Math.sqrt(a[0] * a[0] + a[1] * a[1]);
};
const $$MJS$v2length = (a) => $$v2lengthLocal(a);

const $$MJS$v2lengthSquared = (a) => {
    return a[0] * a[0] + a[1] * a[1];
};

const $$MJS$v2distance = (a, b) => {
    let dx = a[0] - b[0];
    let dy = a[1] - b[1];
    return Math.sqrt(dx * dx + dy * dy);
};

const $$MJS$v2distanceSquared = (a, b) => {
    let dx = a[0] - b[0];
    let dy = a[1] - b[1];
    return dx * dx + dy * dy;
};

const $$MJS$v2normalize = (a) => {
    let r = new Float64Array(2);
    let im = 1.0 / $$v2lengthLocal(a);
    r[0] = a[0] * im;
    r[1] = a[1] * im;
    return r;
};

const $$MJS$v2scale = (k, a) => {
    let r = new Float64Array(2);
    r[0] = a[0] * k;
    r[1] = a[1] * k;
    return r;
};

const $$MJS$v2dot = (a, b) => {
    return a[0] * b[0] + a[1] * b[1];
};

const $$v3temp1Local = new Float64Array(3);
const $$v3temp2Local = new Float64Array(3);
const $$v3temp3Local = new Float64Array(3);

const $$MJS$v3 = (x, y, z) => {
    return new Float64Array([x, y, z]);
};

const $$MJS$v3getX = (a) => {
    return a[0];
};

const $$MJS$v3getY = (a) => {
    return a[1];
};

const $$MJS$v3getZ = (a) => {
    return a[2];
};

const $$MJS$v3setX = (x, a) => {
    return new Float64Array([x, a[1], a[2]]);
};

const $$MJS$v3setY = (y, a) => {
    return new Float64Array([a[0], y, a[2]]);
};

const $$MJS$v3setZ = (z, a) => {
    return new Float64Array([a[0], a[1], z]);
};

const $$MJS$v3toRecord = (a) => {
    return { x: a[0], y: a[1], z: a[2] };
};

const $$MJS$v3fromRecord = (r) => {
    return new Float64Array([r.x, r.y, r.z]);
};

const $$MJS$v3add = (a, b) => {
    let r = new Float64Array(3);
    r[0] = a[0] + b[0];
    r[1] = a[1] + b[1];
    r[2] = a[2] + b[2];
    return r;
};

const $$v3subLocal = (a, b, r) => {
    if (r === undefined) {
        r = new Float64Array(3);
    }
    r[0] = a[0] - b[0];
    r[1] = a[1] - b[1];
    r[2] = a[2] - b[2];
    return r;
};
const $$MJS$v3sub = (a, b) => $$v3subLocal(a, b);

const $$MJS$v3negate = (a) => {
    let r = new Float64Array(3);
    r[0] = -a[0];
    r[1] = -a[1];
    r[2] = -a[2];
    return r;
};

const $$v3directionLocal = (a, b, r) => {
    if (r === undefined) {
        r = new Float64Array(3);
    }
    return $$v3normalizeLocal($$v3subLocal(a, b, r), r);
};
const $$MJS$v3direction = (a, b) => $$v3directionLocal(a, b);

const $$v3lengthLocal = (a) => {
    return Math.sqrt(a[0] * a[0] + a[1] * a[1] + a[2] * a[2]);
};
const $$MJS$v3length = (a) => $$v3lengthLocal(a);

const $$MJS$v3lengthSquared = (a) => {
    return a[0] * a[0] + a[1] * a[1] + a[2] * a[2];
};

const $$MJS$v3distance = (a, b) => {
    let dx = a[0] - b[0];
    let dy = a[1] - b[1];
    let dz = a[2] - b[2];
    return Math.sqrt(dx * dx + dy * dy + dz * dz);
};

const $$MJS$v3distanceSquared = (a, b) => {
    let dx = a[0] - b[0];
    let dy = a[1] - b[1];
    let dz = a[2] - b[2];
    return dx * dx + dy * dy + dz * dz;
};

const $$v3normalizeLocal = (a, r) => {
    if (r === undefined) {
        r = new Float64Array(3);
    }
    let im = 1.0 / $$v3lengthLocal(a);
    r[0] = a[0] * im;
    r[1] = a[1] * im;
    r[2] = a[2] * im;
    return r;
};
const $$MJS$v3normalize = (a) => $$v3normalizeLocal(a);

const $$MJS$v3scale = (k, a) => {
    return new Float64Array([a[0] * k, a[1] * k, a[2] * k]);
};

const $$v3dotLocal = (a, b) => {
    return a[0] * b[0] + a[1] * b[1] + a[2] * b[2];
};
const $$MJS$v3dot = (a, b) => $$v3dotLocal(a, b);

const $$v3crossLocal = (a, b, r) => {
    if (r === undefined) {
        r = new Float64Array(3);
    }
    r[0] = a[1] * b[2] - a[2] * b[1];
    r[1] = a[2] * b[0] - a[0] * b[2];
    r[2] = a[0] * b[1] - a[1] * b[0];
    return r;
};
const $$MJS$v3cross = (a, b) => $$v3crossLocal(a, b);

const $$MJS$v3mul4x4 = (m, v) => {
    let w;
    let tmp = $$v3temp1Local;
    let r = new Float64Array(3);

    tmp[0] = m[3];
    tmp[1] = m[7];
    tmp[2] = m[11];
    w = $$v3dotLocal(v, tmp) + m[15];
    tmp[0] = m[0];
    tmp[1] = m[4];
    tmp[2] = m[8];
    r[0] = ($$v3dotLocal(v, tmp) + m[12]) / w;
    tmp[0] = m[1];
    tmp[1] = m[5];
    tmp[2] = m[9];
    r[1] = ($$v3dotLocal(v, tmp) + m[13]) / w;
    tmp[0] = m[2];
    tmp[1] = m[6];
    tmp[2] = m[10];
    r[2] = ($$v3dotLocal(v, tmp) + m[14]) / w;
    return r;
};

const $$MJS$v4 = (x, y, z, w) => {
    return new Float64Array([x, y, z, w]);
};

const $$MJS$v4getX = (a) => {
    return a[0];
};

const $$MJS$v4getY = (a) => {
    return a[1];
};

const $$MJS$v4getZ = (a) => {
    return a[2];
};

const $$MJS$v4getW = (a) => {
    return a[3];
};

const $$MJS$v4setX = (x, a) => {
    return new Float64Array([x, a[1], a[2], a[3]]);
};

const $$MJS$v4setY = (y, a) => {
    return new Float64Array([a[0], y, a[2], a[3]]);
};

const $$MJS$v4setZ = (z, a) => {
    return new Float64Array([a[0], a[1], z, a[3]]);
};

const $$MJS$v4setW = (w, a) => {
    return new Float64Array([a[0], a[1], a[2], w]);
};

const $$MJS$v4toRecord = (a) => {
    return { x: a[0], y: a[1], z: a[2], w: a[3] };
};

const $$MJS$v4fromRecord = (r) => {
    return new Float64Array([r.x, r.y, r.z, r.w]);
};

const $$MJS$v4add = (a, b) => {
    let r = new Float64Array(4);
    r[0] = a[0] + b[0];
    r[1] = a[1] + b[1];
    r[2] = a[2] + b[2];
    r[3] = a[3] + b[3];
    return r;
};

const $$MJS$v4sub = (a, b) => {
    let r = new Float64Array(4);
    r[0] = a[0] - b[0];
    r[1] = a[1] - b[1];
    r[2] = a[2] - b[2];
    r[3] = a[3] - b[3];
    return r;
};

const $$MJS$v4negate = (a) => {
    let r = new Float64Array(4);
    r[0] = -a[0];
    r[1] = -a[1];
    r[2] = -a[2];
    r[3] = -a[3];
    return r;
};

const $$MJS$v4direction = (a, b) => {
    let r = new Float64Array(4);
    r[0] = a[0] - b[0];
    r[1] = a[1] - b[1];
    r[2] = a[2] - b[2];
    r[3] = a[3] - b[3];
    let im = 1.0 / $$v4lengthLocal(r);
    r[0] = r[0] * im;
    r[1] = r[1] * im;
    r[2] = r[2] * im;
    r[3] = r[3] * im;
    return r;
};

const $$v4lengthLocal = (a) => {
    return Math.sqrt(a[0] * a[0] + a[1] * a[1] + a[2] * a[2] + a[3] * a[3]);
};
const $$MJS$v4length = (a) => $$v4lengthLocal(a);

const $$MJS$v4lengthSquared = (a) => {
    return a[0] * a[0] + a[1] * a[1] + a[2] * a[2] + a[3] * a[3];
};

const $$MJS$v4distance = (a, b) => {
    let dx = a[0] - b[0];
    let dy = a[1] - b[1];
    let dz = a[2] - b[2];
    let dw = a[3] - b[3];
    return Math.sqrt(dx * dx + dy * dy + dz * dz + dw * dw);
};

const $$MJS$v4distanceSquared = (a, b) => {
    let dx = a[0] - b[0];
    let dy = a[1] - b[1];
    let dz = a[2] - b[2];
    let dw = a[3] - b[3];
    return dx * dx + dy * dy + dz * dz + dw * dw;
};

const $$MJS$v4normalize = (a) => {
    let r = new Float64Array(4);
    let im = 1.0 / $$v4lengthLocal(a);
    r[0] = a[0] * im;
    r[1] = a[1] * im;
    r[2] = a[2] * im;
    r[3] = a[3] * im;
    return r;
};

const $$MJS$v4scale = (k, a) => {
    let r = new Float64Array(4);
    r[0] = a[0] * k;
    r[1] = a[1] * k;
    r[2] = a[2] * k;
    r[3] = a[3] * k;
    return r;
};

const $$MJS$v4dot = (a, b) => {
    return a[0] * b[0] + a[1] * b[1] + a[2] * b[2] + a[3] * b[3];
};

const $$m4x4temp1Local = new Float64Array(16);
const $$m4x4temp2Local = new Float64Array(16);

const $$MJS$m4x4identity = new Float64Array([
    1.0, 0.0, 0.0, 0.0,
    0.0, 1.0, 0.0, 0.0,
    0.0, 0.0, 1.0, 0.0,
    0.0, 0.0, 0.0, 1.0
]);

const $$MJS$m4x4fromRecord = (r) => {
    let m = new Float64Array(16);
    m[0] = r.m11;
    m[1] = r.m21;
    m[2] = r.m31;
    m[3] = r.m41;
    m[4] = r.m12;
    m[5] = r.m22;
    m[6] = r.m32;
    m[7] = r.m42;
    m[8] = r.m13;
    m[9] = r.m23;
    m[10] = r.m33;
    m[11] = r.m43;
    m[12] = r.m14;
    m[13] = r.m24;
    m[14] = r.m34;
    m[15] = r.m44;
    return m;
};

const $$MJS$m4x4toRecord = (m) => {
    return {
        m11: m[0], m21: m[1], m31: m[2], m41: m[3],
        m12: m[4], m22: m[5], m32: m[6], m42: m[7],
        m13: m[8], m23: m[9], m33: m[10], m43: m[11],
        m14: m[12], m24: m[13], m34: m[14], m44: m[15]
    };
};

const $$MJS$m4x4inverse = (m) => {
    let r = new Float64Array(16);

    r[0] = m[5] * m[10] * m[15] - m[5] * m[11] * m[14] - m[9] * m[6] * m[15] +
        m[9] * m[7] * m[14] + m[13] * m[6] * m[11] - m[13] * m[7] * m[10];
    r[4] = -m[4] * m[10] * m[15] + m[4] * m[11] * m[14] + m[8] * m[6] * m[15] -
        m[8] * m[7] * m[14] - m[12] * m[6] * m[11] + m[12] * m[7] * m[10];
    r[8] = m[4] * m[9] * m[15] - m[4] * m[11] * m[13] - m[8] * m[5] * m[15] +
        m[8] * m[7] * m[13] + m[12] * m[5] * m[11] - m[12] * m[7] * m[9];
    r[12] = -m[4] * m[9] * m[14] + m[4] * m[10] * m[13] + m[8] * m[5] * m[14] -
        m[8] * m[6] * m[13] - m[12] * m[5] * m[10] + m[12] * m[6] * m[9];
    r[1] = -m[1] * m[10] * m[15] + m[1] * m[11] * m[14] + m[9] * m[2] * m[15] -
        m[9] * m[3] * m[14] - m[13] * m[2] * m[11] + m[13] * m[3] * m[10];
    r[5] = m[0] * m[10] * m[15] - m[0] * m[11] * m[14] - m[8] * m[2] * m[15] +
        m[8] * m[3] * m[14] + m[12] * m[2] * m[11] - m[12] * m[3] * m[10];
    r[9] = -m[0] * m[9] * m[15] + m[0] * m[11] * m[13] + m[8] * m[1] * m[15] -
        m[8] * m[3] * m[13] - m[12] * m[1] * m[11] + m[12] * m[3] * m[9];
    r[13] = m[0] * m[9] * m[14] - m[0] * m[10] * m[13] - m[8] * m[1] * m[14] +
        m[8] * m[2] * m[13] + m[12] * m[1] * m[10] - m[12] * m[2] * m[9];
    r[2] = m[1] * m[6] * m[15] - m[1] * m[7] * m[14] - m[5] * m[2] * m[15] +
        m[5] * m[3] * m[14] + m[13] * m[2] * m[7] - m[13] * m[3] * m[6];
    r[6] = -m[0] * m[6] * m[15] + m[0] * m[7] * m[14] + m[4] * m[2] * m[15] -
        m[4] * m[3] * m[14] - m[12] * m[2] * m[7] + m[12] * m[3] * m[6];
    r[10] = m[0] * m[5] * m[15] - m[0] * m[7] * m[13] - m[4] * m[1] * m[15] +
        m[4] * m[3] * m[13] + m[12] * m[1] * m[7] - m[12] * m[3] * m[5];
    r[14] = -m[0] * m[5] * m[14] + m[0] * m[6] * m[13] + m[4] * m[1] * m[14] -
        m[4] * m[2] * m[13] - m[12] * m[1] * m[6] + m[12] * m[2] * m[5];
    r[3] = -m[1] * m[6] * m[11] + m[1] * m[7] * m[10] + m[5] * m[2] * m[11] -
        m[5] * m[3] * m[10] - m[9] * m[2] * m[7] + m[9] * m[3] * m[6];
    r[7] = m[0] * m[6] * m[11] - m[0] * m[7] * m[10] - m[4] * m[2] * m[11] +
        m[4] * m[3] * m[10] + m[8] * m[2] * m[7] - m[8] * m[3] * m[6];
    r[11] = -m[0] * m[5] * m[11] + m[0] * m[7] * m[9] + m[4] * m[1] * m[11] -
        m[4] * m[3] * m[9] - m[8] * m[1] * m[7] + m[8] * m[3] * m[5];
    r[15] = m[0] * m[5] * m[10] - m[0] * m[6] * m[9] - m[4] * m[1] * m[10] +
        m[4] * m[2] * m[9] + m[8] * m[1] * m[6] - m[8] * m[2] * m[5];

    let det = m[0] * r[0] + m[1] * r[4] + m[2] * r[8] + m[3] * r[12];

    if (det === 0) {
        return "Nothing";
    }

    det = 1.0 / det;

    for (let i = 0; i < 16; i = i + 1) {
        r[i] = r[i] * det;
    }

    return { _0: r };
};

const $$MJS$m4x4inverseOrthonormal = (m) => {
    let r = $$m4x4transposeLocal(m);
    let t = [m[12], m[13], m[14]];
    r[3] = r[7] = r[11] = 0;
    r[12] = -$$v3dotLocal([r[0], r[4], r[8]], t);
    r[13] = -$$v3dotLocal([r[1], r[5], r[9]], t);
    r[14] = -$$v3dotLocal([r[2], r[6], r[10]], t);
    return r;
};

const $$m4x4makeFrustumLocal = (left, right, bottom, top, znear, zfar) => {
    let r = new Float64Array(16);

    r[0] = 2 * znear / (right - left);
    r[1] = 0;
    r[2] = 0;
    r[3] = 0;
    r[4] = 0;
    r[5] = 2 * znear / (top - bottom);
    r[6] = 0;
    r[7] = 0;
    r[8] = (right + left) / (right - left);
    r[9] = (top + bottom) / (top - bottom);
    r[10] = -(zfar + znear) / (zfar - znear);
    r[11] = -1;
    r[12] = 0;
    r[13] = 0;
    r[14] = -2 * zfar * znear / (zfar - znear);
    r[15] = 0;

    return r;
};
const $$MJS$m4x4makeFrustum = (left, right, bottom, top, znear, zfar) => $$m4x4makeFrustumLocal(left, right, bottom, top, znear, zfar);

const $$MJS$m4x4makePerspective = (fovy, aspect, znear, zfar) => {
    let ymax = znear * Math.tan(fovy * Math.PI / 360.0);
    let ymin = -ymax;
    let xmin = ymin * aspect;
    let xmax = ymax * aspect;

    return $$m4x4makeFrustumLocal(xmin, xmax, ymin, ymax, znear, zfar);
};

const $$m4x4makeOrthoLocal = (left, right, bottom, top, znear, zfar) => {
    let r = new Float64Array(16);

    r[0] = 2 / (right - left);
    r[1] = 0;
    r[2] = 0;
    r[3] = 0;
    r[4] = 0;
    r[5] = 2 / (top - bottom);
    r[6] = 0;
    r[7] = 0;
    r[8] = 0;
    r[9] = 0;
    r[10] = -2 / (zfar - znear);
    r[11] = 0;
    r[12] = -(right + left) / (right - left);
    r[13] = -(top + bottom) / (top - bottom);
    r[14] = -(zfar + znear) / (zfar - znear);
    r[15] = 1;

    return r;
};
const $$MJS$m4x4makeOrtho = (left, right, bottom, top, znear, zfar) => $$m4x4makeOrthoLocal(left, right, bottom, top, znear, zfar);

const $$MJS$m4x4makeOrtho2D = (left, right, bottom, top) => {
    return $$m4x4makeOrthoLocal(left, right, bottom, top, -1, 1);
};

const $$m4x4mulLocal = (a, b) => {
    let r = new Float64Array(16);
    let a11 = a[0];
    let a21 = a[1];
    let a31 = a[2];
    let a41 = a[3];
    let a12 = a[4];
    let a22 = a[5];
    let a32 = a[6];
    let a42 = a[7];
    let a13 = a[8];
    let a23 = a[9];
    let a33 = a[10];
    let a43 = a[11];
    let a14 = a[12];
    let a24 = a[13];
    let a34 = a[14];
    let a44 = a[15];
    let b11 = b[0];
    let b21 = b[1];
    let b31 = b[2];
    let b41 = b[3];
    let b12 = b[4];
    let b22 = b[5];
    let b32 = b[6];
    let b42 = b[7];
    let b13 = b[8];
    let b23 = b[9];
    let b33 = b[10];
    let b43 = b[11];
    let b14 = b[12];
    let b24 = b[13];
    let b34 = b[14];
    let b44 = b[15];

    r[0] = a11 * b11 + a12 * b21 + a13 * b31 + a14 * b41;
    r[1] = a21 * b11 + a22 * b21 + a23 * b31 + a24 * b41;
    r[2] = a31 * b11 + a32 * b21 + a33 * b31 + a34 * b41;
    r[3] = a41 * b11 + a42 * b21 + a43 * b31 + a44 * b41;
    r[4] = a11 * b12 + a12 * b22 + a13 * b32 + a14 * b42;
    r[5] = a21 * b12 + a22 * b22 + a23 * b32 + a24 * b42;
    r[6] = a31 * b12 + a32 * b22 + a33 * b32 + a34 * b42;
    r[7] = a41 * b12 + a42 * b22 + a43 * b32 + a44 * b42;
    r[8] = a11 * b13 + a12 * b23 + a13 * b33 + a14 * b43;
    r[9] = a21 * b13 + a22 * b23 + a23 * b33 + a24 * b43;
    r[10] = a31 * b13 + a32 * b23 + a33 * b33 + a34 * b43;
    r[11] = a41 * b13 + a42 * b23 + a43 * b33 + a44 * b43;
    r[12] = a11 * b14 + a12 * b24 + a13 * b34 + a14 * b44;
    r[13] = a21 * b14 + a22 * b24 + a23 * b34 + a24 * b44;
    r[14] = a31 * b14 + a32 * b24 + a33 * b34 + a34 * b44;
    r[15] = a41 * b14 + a42 * b24 + a43 * b34 + a44 * b44;

    return r;
};
const $$MJS$m4x4mul = (a, b) => $$m4x4mulLocal(a, b);

const $$MJS$m4x4mulAffine = (a, b) => {
    let r = new Float64Array(16);
    let a11 = a[0];
    let a21 = a[1];
    let a31 = a[2];
    let a12 = a[4];
    let a22 = a[5];
    let a32 = a[6];
    let a13 = a[8];
    let a23 = a[9];
    let a33 = a[10];
    let a14 = a[12];
    let a24 = a[13];
    let a34 = a[14];

    let b11 = b[0];
    let b21 = b[1];
    let b31 = b[2];
    let b12 = b[4];
    let b22 = b[5];
    let b32 = b[6];
    let b13 = b[8];
    let b23 = b[9];
    let b33 = b[10];
    let b14 = b[12];
    let b24 = b[13];
    let b34 = b[14];

    r[0] = a11 * b11 + a12 * b21 + a13 * b31;
    r[1] = a21 * b11 + a22 * b21 + a23 * b31;
    r[2] = a31 * b11 + a32 * b21 + a33 * b31;
    r[3] = 0;
    r[4] = a11 * b12 + a12 * b22 + a13 * b32;
    r[5] = a21 * b12 + a22 * b22 + a23 * b32;
    r[6] = a31 * b12 + a32 * b22 + a33 * b32;
    r[7] = 0;
    r[8] = a11 * b13 + a12 * b23 + a13 * b33;
    r[9] = a21 * b13 + a22 * b23 + a23 * b33;
    r[10] = a31 * b13 + a32 * b23 + a33 * b33;
    r[11] = 0;
    r[12] = a11 * b14 + a12 * b24 + a13 * b34 + a14;
    r[13] = a21 * b14 + a22 * b24 + a23 * b34 + a24;
    r[14] = a31 * b14 + a32 * b24 + a33 * b34 + a34;
    r[15] = 1;

    return r;
};

const $$MJS$m4x4makeRotate = (angle, axis) => {
    let r = new Float64Array(16);
    axis = $$v3normalizeLocal(axis, $$v3temp1Local);
    let x = axis[0];
    let y = axis[1];
    let z = axis[2];
    let c = Math.cos(angle);
    let c1 = 1 - c;
    let s = Math.sin(angle);

    r[0] = x * x * c1 + c;
    r[1] = y * x * c1 + z * s;
    r[2] = z * x * c1 - y * s;
    r[3] = 0;
    r[4] = x * y * c1 - z * s;
    r[5] = y * y * c1 + c;
    r[6] = y * z * c1 + x * s;
    r[7] = 0;
    r[8] = x * z * c1 + y * s;
    r[9] = y * z * c1 - x * s;
    r[10] = z * z * c1 + c;
    r[11] = 0;
    r[12] = 0;
    r[13] = 0;
    r[14] = 0;
    r[15] = 1;

    return r;
};

const $$MJS$m4x4rotate = (angle, axis, m) => {
    let r = new Float64Array(16);
    let im = 1.0 / $$v3lengthLocal(axis);
    let x = axis[0] * im;
    let y = axis[1] * im;
    let z = axis[2] * im;
    let c = Math.cos(angle);
    let c1 = 1 - c;
    let s = Math.sin(angle);
    let xs = x * s;
    let ys = y * s;
    let zs = z * s;
    let xyc1 = x * y * c1;
    let xzc1 = x * z * c1;
    let yzc1 = y * z * c1;
    let t11 = x * x * c1 + c;
    let t21 = xyc1 + zs;
    let t31 = xzc1 - ys;
    let t12 = xyc1 - zs;
    let t22 = y * y * c1 + c;
    let t32 = yzc1 + xs;
    let t13 = xzc1 + ys;
    let t23 = yzc1 - xs;
    let t33 = z * z * c1 + c;
    let m11 = m[0], m21 = m[1], m31 = m[2], m41 = m[3];
    let m12 = m[4], m22 = m[5], m32 = m[6], m42 = m[7];
    let m13 = m[8], m23 = m[9], m33 = m[10], m43 = m[11];
    let m14 = m[12], m24 = m[13], m34 = m[14], m44 = m[15];

    r[0] = m11 * t11 + m12 * t21 + m13 * t31;
    r[1] = m21 * t11 + m22 * t21 + m23 * t31;
    r[2] = m31 * t11 + m32 * t21 + m33 * t31;
    r[3] = m41 * t11 + m42 * t21 + m43 * t31;
    r[4] = m11 * t12 + m12 * t22 + m13 * t32;
    r[5] = m21 * t12 + m22 * t22 + m23 * t32;
    r[6] = m31 * t12 + m32 * t22 + m33 * t32;
    r[7] = m41 * t12 + m42 * t22 + m43 * t32;
    r[8] = m11 * t13 + m12 * t23 + m13 * t33;
    r[9] = m21 * t13 + m22 * t23 + m23 * t33;
    r[10] = m31 * t13 + m32 * t23 + m33 * t33;
    r[11] = m41 * t13 + m42 * t23 + m43 * t33;
    r[12] = m14,
    r[13] = m24;
    r[14] = m34;
    r[15] = m44;

    return r;
};

const $$m4x4makeScale3Local = (x, y, z) => {
    let r = new Float64Array(16);

    r[0] = x;
    r[1] = 0;
    r[2] = 0;
    r[3] = 0;
    r[4] = 0;
    r[5] = y;
    r[6] = 0;
    r[7] = 0;
    r[8] = 0;
    r[9] = 0;
    r[10] = z;
    r[11] = 0;
    r[12] = 0;
    r[13] = 0;
    r[14] = 0;
    r[15] = 1;

    return r;
};
const $$MJS$m4x4makeScale3 = (x, y, z) => $$m4x4makeScale3Local(x, y, z);

const $$MJS$m4x4makeScale = (v) => {
    return $$m4x4makeScale3Local(v[0], v[1], v[2]);
};

const $$MJS$m4x4scale3 = (x, y, z, m) => {
    let r = new Float64Array(16);

    r[0] = m[0] * x;
    r[1] = m[1] * x;
    r[2] = m[2] * x;
    r[3] = m[3] * x;
    r[4] = m[4] * y;
    r[5] = m[5] * y;
    r[6] = m[6] * y;
    r[7] = m[7] * y;
    r[8] = m[8] * z;
    r[9] = m[9] * z;
    r[10] = m[10] * z;
    r[11] = m[11] * z;
    r[12] = m[12];
    r[13] = m[13];
    r[14] = m[14];
    r[15] = m[15];

    return r;
};

const $$MJS$m4x4scale = (v, m) => {
    let r = new Float64Array(16);
    let x = v[0];
    let y = v[1];
    let z = v[2];

    r[0] = m[0] * x;
    r[1] = m[1] * x;
    r[2] = m[2] * x;
    r[3] = m[3] * x;
    r[4] = m[4] * y;
    r[5] = m[5] * y;
    r[6] = m[6] * y;
    r[7] = m[7] * y;
    r[8] = m[8] * z;
    r[9] = m[9] * z;
    r[10] = m[10] * z;
    r[11] = m[11] * z;
    r[12] = m[12];
    r[13] = m[13];
    r[14] = m[14];
    r[15] = m[15];

    return r;
};

const $$m4x4makeTranslate3Local = (x, y, z) => {
    let r = new Float64Array(16);

    r[0] = 1;
    r[1] = 0;
    r[2] = 0;
    r[3] = 0;
    r[4] = 0;
    r[5] = 1;
    r[6] = 0;
    r[7] = 0;
    r[8] = 0;
    r[9] = 0;
    r[10] = 1;
    r[11] = 0;
    r[12] = x;
    r[13] = y;
    r[14] = z;
    r[15] = 1;

    return r;
};
const $$MJS$m4x4makeTranslate3 = (x, y, z) => $$m4x4makeTranslate3Local(x, y, z);

const $$MJS$m4x4makeTranslate = (v) => {
    return $$m4x4makeTranslate3Local(v[0], v[1], v[2]);
};

const $$MJS$m4x4translate3 = (x, y, z, m) => {
    let r = new Float64Array(16);
    let m11 = m[0];
    let m21 = m[1];
    let m31 = m[2];
    let m41 = m[3];
    let m12 = m[4];
    let m22 = m[5];
    let m32 = m[6];
    let m42 = m[7];
    let m13 = m[8];
    let m23 = m[9];
    let m33 = m[10];
    let m43 = m[11];

    r[0] = m11;
    r[1] = m21;
    r[2] = m31;
    r[3] = m41;
    r[4] = m12;
    r[5] = m22;
    r[6] = m32;
    r[7] = m42;
    r[8] = m13;
    r[9] = m23;
    r[10] = m33;
    r[11] = m43;
    r[12] = m11 * x + m12 * y + m13 * z + m[12];
    r[13] = m21 * x + m22 * y + m23 * z + m[13];
    r[14] = m31 * x + m32 * y + m33 * z + m[14];
    r[15] = m41 * x + m42 * y + m43 * z + m[15];

    return r;
};

const $$MJS$m4x4translate = (v, m) => {
    let r = new Float64Array(16);
    let x = v[0];
    let y = v[1];
    let z = v[2];
    let m11 = m[0];
    let m21 = m[1];
    let m31 = m[2];
    let m41 = m[3];
    let m12 = m[4];
    let m22 = m[5];
    let m32 = m[6];
    let m42 = m[7];
    let m13 = m[8];
    let m23 = m[9];
    let m33 = m[10];
    let m43 = m[11];

    r[0] = m11;
    r[1] = m21;
    r[2] = m31;
    r[3] = m41;
    r[4] = m12;
    r[5] = m22;
    r[6] = m32;
    r[7] = m42;
    r[8] = m13;
    r[9] = m23;
    r[10] = m33;
    r[11] = m43;
    r[12] = m11 * x + m12 * y + m13 * z + m[12];
    r[13] = m21 * x + m22 * y + m23 * z + m[13];
    r[14] = m31 * x + m32 * y + m33 * z + m[14];
    r[15] = m41 * x + m42 * y + m43 * z + m[15];

    return r;
};

const $$MJS$m4x4makeLookAt = (eye, center, up) => {
    let z = $$v3directionLocal(eye, center, $$v3temp1Local);
    let x = $$v3normalizeLocal($$v3crossLocal(up, z, $$v3temp2Local), $$v3temp2Local);
    let y = $$v3normalizeLocal($$v3crossLocal(z, x, $$v3temp3Local), $$v3temp3Local);
    let tm1 = $$m4x4temp1Local;
    let tm2 = $$m4x4temp2Local;

    tm1[0] = x[0];
    tm1[1] = y[0];
    tm1[2] = z[0];
    tm1[3] = 0;
    tm1[4] = x[1];
    tm1[5] = y[1];
    tm1[6] = z[1];
    tm1[7] = 0;
    tm1[8] = x[2];
    tm1[9] = y[2];
    tm1[10] = z[2];
    tm1[11] = 0;
    tm1[12] = 0;
    tm1[13] = 0;
    tm1[14] = 0;
    tm1[15] = 1;

    tm2[0] = 1; tm2[1] = 0; tm2[2] = 0; tm2[3] = 0;
    tm2[4] = 0; tm2[5] = 1; tm2[6] = 0; tm2[7] = 0;
    tm2[8] = 0; tm2[9] = 0; tm2[10] = 1; tm2[11] = 0;
    tm2[12] = -eye[0]; tm2[13] = -eye[1]; tm2[14] = -eye[2]; tm2[15] = 1;

    return $$m4x4mulLocal(tm1, tm2);
};

const $$m4x4transposeLocal = (m) => {
    let r = new Float64Array(16);

    r[0] = m[0]; r[1] = m[4]; r[2] = m[8]; r[3] = m[12];
    r[4] = m[1]; r[5] = m[5]; r[6] = m[9]; r[7] = m[13];
    r[8] = m[2]; r[9] = m[6]; r[10] = m[10]; r[11] = m[14];
    r[12] = m[3]; r[13] = m[7]; r[14] = m[11]; r[15] = m[15];

    return r;
};
const $$MJS$m4x4transpose = (m) => $$m4x4transposeLocal(m);

const $$MJS$m4x4makeBasis = (vx, vy, vz) => {
    let r = new Float64Array(16);

    r[0] = vx[0];
    r[1] = vx[1];
    r[2] = vx[2];
    r[3] = 0;
    r[4] = vy[0];
    r[5] = vy[1];
    r[6] = vy[2];
    r[7] = 0;
    r[8] = vz[0];
    r[9] = vz[1];
    r[10] = vz[2];
    r[11] = 0;
    r[12] = 0;
    r[13] = 0;
    r[14] = 0;
    r[15] = 1;

    return r;
};

export {
  $$MJS$v2,
  $$MJS$v2getX,
  $$MJS$v2getY,
  $$MJS$v2setX,
  $$MJS$v2setY,
  $$MJS$v2toRecord,
  $$MJS$v2fromRecord,
  $$MJS$v2add,
  $$MJS$v2sub,
  $$MJS$v2negate,
  $$MJS$v2direction,
  $$MJS$v2length,
  $$MJS$v2lengthSquared,
  $$MJS$v2distance,
  $$MJS$v2distanceSquared,
  $$MJS$v2normalize,
  $$MJS$v2scale,
  $$MJS$v2dot,
  $$MJS$v3,
  $$MJS$v3getX,
  $$MJS$v3getY,
  $$MJS$v3getZ,
  $$MJS$v3setX,
  $$MJS$v3setY,
  $$MJS$v3setZ,
  $$MJS$v3toRecord,
  $$MJS$v3fromRecord,
  $$MJS$v3add,
  $$MJS$v3sub,
  $$MJS$v3negate,
  $$MJS$v3direction,
  $$MJS$v3length,
  $$MJS$v3lengthSquared,
  $$MJS$v3distance,
  $$MJS$v3distanceSquared,
  $$MJS$v3normalize,
  $$MJS$v3scale,
  $$MJS$v3dot,
  $$MJS$v3cross,
  $$MJS$v3mul4x4,
  $$MJS$v4,
  $$MJS$v4getX,
  $$MJS$v4getY,
  $$MJS$v4getZ,
  $$MJS$v4getW,
  $$MJS$v4setX,
  $$MJS$v4setY,
  $$MJS$v4setZ,
  $$MJS$v4setW,
  $$MJS$v4toRecord,
  $$MJS$v4fromRecord,
  $$MJS$v4add,
  $$MJS$v4sub,
  $$MJS$v4negate,
  $$MJS$v4direction,
  $$MJS$v4length,
  $$MJS$v4lengthSquared,
  $$MJS$v4distance,
  $$MJS$v4distanceSquared,
  $$MJS$v4normalize,
  $$MJS$v4scale,
  $$MJS$v4dot,
  $$MJS$m4x4identity,
  $$MJS$m4x4fromRecord,
  $$MJS$m4x4toRecord,
  $$MJS$m4x4inverse,
  $$MJS$m4x4inverseOrthonormal,
  $$MJS$m4x4makeFrustum,
  $$MJS$m4x4makePerspective,
  $$MJS$m4x4makeOrtho,
  $$MJS$m4x4makeOrtho2D,
  $$MJS$m4x4mul,
  $$MJS$m4x4mulAffine,
  $$MJS$m4x4makeRotate,
  $$MJS$m4x4rotate,
  $$MJS$m4x4makeScale3,
  $$MJS$m4x4makeScale,
  $$MJS$m4x4scale3,
  $$MJS$m4x4scale,
  $$MJS$m4x4makeTranslate3,
  $$MJS$m4x4makeTranslate,
  $$MJS$m4x4translate3,
  $$MJS$m4x4translate,
  $$MJS$m4x4makeLookAt,
  $$MJS$m4x4transpose,
  $$MJS$m4x4makeBasis,
};
