let Point = fn(T, x @ T(..), y @ T(..)) unit

let PointPoint = fn(
    T,
    x1 @ T(..),
    y1 @ T(..),
    x2 @ T(..),
    y2 @ T(..),
) {
    let PointT = fn(x @ T(..), y @ T(..)) Point(T, x, y)

    Point(
        PointT,
        PointT(x1, y1).,
        PointT(x2, y2).,
    )
}

PointPoint(Int, 1, 2, 3, 4) // Doesn't work because PointT is not Point

// Constructor ID extension
let Point = fn[T](T, x @ T(..), y @ T(..)) unit

// Alias with parameter
let PointT = pt(T, x @ T(..), y @ T(..)) Point(T, x, y)

let PointPoint = pt(
    T,
    x1 @ T(..),
    y1 @ T(..),
    x2 @ T(..),
    y2 @ T(..),
) Point(
    PointT(T, x1, y1).,
    PointT(T, x2, y2).,
)

// Inline alias with parameter
Point(
    pt(x @ Int(..), y @ Int(..)) Point(x, y), // basically translate to Point(Int(..), Int(..))
    Point(Int, 1, 2).,
    Point(Int, 3, 4).,
)