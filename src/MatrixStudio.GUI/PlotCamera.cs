namespace MatrixStudio.Gui;

/// <summary>A point in camera coordinates: X to the right, Y up on screen, Depth along the view direction.</summary>
public readonly record struct CameraPoint(double X, double Y, double Depth);

/// <summary>
/// The view of the 3D plot: right-handed world coordinates with z up. The camera looks at the target from
/// azimuth Yaw (degrees, measured from +x towards +y) and elevation Pitch (degrees above the xy plane),
/// Distance away. Everything is double; no System.Numerics (Single) types.
/// </summary>
public readonly record struct PlotCamera(double Yaw, double Pitch, double Distance, double TargetX, double TargetY, double TargetZ,
    double FovY, bool Orthographic)
{
    public const double DefaultYaw = -35, DefaultPitch = 25, DefaultFovY = 40, MaxPitch = 89;
    public const double MinDistance = 0.05, MaxDistance = 2000;

    public static PlotCamera Default(bool orthographic = false) =>
        new(DefaultYaw, DefaultPitch, 8, 0, 0, 0, DefaultFovY, orthographic);

    /// <summary>The camera's unit vectors (right, up, forward) in world coordinates, computed once per frame.</summary>
    public CameraBasis Basis()
    {
        double yaw = Yaw * Math.PI / 180, pitch = Pitch * Math.PI / 180;
        double cp = Math.Cos(pitch), sp = Math.Sin(pitch), cy = Math.Cos(yaw), sy = Math.Sin(yaw);
        // Forward points from the camera to the target; the camera sits at target − Distance · forward.
        double fx = -cp * cy, fy = -cp * sy, fz = -sp;
        // Right = forward × z, normalized (|forward × z| = cos pitch > 0 while |pitch| < 90°).
        double rx = -sy, ry = cy, rz = 0;
        // Up = right × forward.
        double ux = ry * fz - rz * fy, uy = rz * fx - rx * fz, uz = rx * fy - ry * fx;
        return new(rx, ry, rz, ux, uy, uz, fx, fy, fz, TargetX, TargetY, TargetZ, Distance);
    }

    public CameraPoint ToCamera(double x, double y, double z) => Basis().ToCamera(x, y, z);

    /// <summary>DIPs per world unit at the target distance (the scale of an orthographic view).</summary>
    public double PixelsPerUnit(double height) => height / 2 / (Distance * Math.Tan(FovY * Math.PI / 360));

    /// <summary>
    /// Camera coordinates to screen DIPs in a width × height viewport, y down. Perspective divides by depth,
    /// which must be positive (clip at the near plane first); orthographic ignores depth.
    /// </summary>
    public PlotPoint ToScreen(CameraPoint p, double width, double height)
    {
        double scale = Orthographic ? PixelsPerUnit(height) : height / 2 / Math.Tan(FovY * Math.PI / 360) / p.Depth;
        return new(width / 2 + p.X * scale, height / 2 - p.Y * scale);
    }

    /// <summary>The near clipping depth for a perspective view.</summary>
    public double Near => Distance * 0.02;

    /// <summary>Turns the camera about the target; the elevation stays within ±89°.</summary>
    public PlotCamera Orbit(double dYaw, double dPitch) =>
        this with { Yaw = Wrap(Yaw + dYaw), Pitch = Math.Clamp(Pitch + dPitch, -MaxPitch, MaxPitch) };

    /// <summary>Moves towards the target by factor (&gt; 1 closer, &lt; 1 farther).</summary>
    public PlotCamera Dolly(double factor) =>
        factor > 0 && double.IsFinite(factor) ? this with { Distance = Math.Clamp(Distance / factor, MinDistance, MaxDistance) } : this;

    /// <summary>Moves the target so the scene follows the pointer by (dx, dy) DIPs in a viewport of the given height.</summary>
    public PlotCamera Pan(double dx, double dy, double height)
    {
        double unit = 1 / PixelsPerUnit(height);
        var b = Basis();
        double right = -dx * unit, up = dy * unit;
        return this with
        {
            TargetX = TargetX + right * b.RightX + up * b.UpX,
            TargetY = TargetY + right * b.RightY + up * b.UpY,
            TargetZ = TargetZ + right * b.RightZ + up * b.UpZ
        };
    }

    /// <summary>
    /// Centres the box and moves the camera so the box's bounding sphere fits in a width × height viewport
    /// with a little margin, in either projection. The angles and the projection are kept.
    /// </summary>
    public PlotCamera Fit(double minX, double maxX, double minY, double maxY, double minZ, double maxZ, double width, double height)
    {
        double dx = maxX - minX, dy = maxY - minY, dz = maxZ - minZ;
        double radius = Math.Max(1e-6, Math.Sqrt(dx * dx + dy * dy + dz * dz) / 2) * 1.08;
        double halfY = FovY * Math.PI / 360;
        double halfX = Math.Atan(Math.Tan(halfY) * Math.Max(width, 1) / Math.Max(height, 1));
        double half = Math.Min(halfX, halfY);
        double distance = Orthographic ? radius / Math.Tan(half) : radius / Math.Sin(half);
        return this with
        {
            TargetX = (minX + maxX) / 2, TargetY = (minY + maxY) / 2, TargetZ = (minZ + maxZ) / 2,
            Distance = Math.Clamp(distance, MinDistance, MaxDistance)
        };
    }

    private static double Wrap(double degrees) => degrees - 360 * Math.Floor((degrees + 180) / 360);
}

/// <summary>A camera's orientation, precomputed so a frame projects thousands of points without trigonometry.</summary>
public readonly record struct CameraBasis(double RightX, double RightY, double RightZ, double UpX, double UpY, double UpZ,
    double ForwardX, double ForwardY, double ForwardZ, double TargetX, double TargetY, double TargetZ, double Distance)
{
    public CameraPoint ToCamera(double x, double y, double z)
    {
        double px = x - TargetX, py = y - TargetY, pz = z - TargetZ;
        return new(px * RightX + py * RightY + pz * RightZ,
                   px * UpX + py * UpY + pz * UpZ,
                   Distance + px * ForwardX + py * ForwardY + pz * ForwardZ);
    }
}
