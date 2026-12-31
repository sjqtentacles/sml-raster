(* sml-raster demo 2: batch drawing on one canvas.  Everything here is drawn
   inside a single `withCanvas` call, so the image is copied once however many
   shapes there are.  It shows `Over` compositing, a clip rectangle, the extra
   shapes, path fills under both rules, strokes with joins and caps, and the
   anti-aliased primitives, and writes assets/paths.png. *)

local
  structure C = Raster.Canvas

  fun rgba (r, g, b, a) : Image.rgba8 =
    { r = Word8.fromInt r, g = Word8.fromInt g
    , b = Word8.fromInt b, a = Word8.fromInt a }

  val width = 480
  val height = 300

  fun pen (w, cap, join) =
    { width = w, cap = cap, join = join, miterLimit = 10.0, closed = false
    , antialias = true }

  (* a five-pointed star, drawn by joining every second corner *)
  fun star (cx, cy) = map (fn (x, y) => (cx + x, cy + y))
    [(0.0, ~46.0), (27.0, 37.0), (~44.0, ~14.0), (44.0, ~14.0), (~27.0, 37.0)]

  fun scene c =
    let
      val ink = rgba (236, 239, 244, 255)
    in
      (* translucent panels: Over blends them with the background *)
      C.setMode c Raster.Over;
      C.fillRoundRect c { x = 12, y = 12, w = 140, h = 132, radius = 14 } (rgba (255, 255, 255, 28));
      C.fillRoundRect c { x = 170, y = 12, w = 140, h = 132, radius = 14 } (rgba (255, 255, 255, 28));
      C.fillRoundRect c { x = 328, y = 12, w = 140, h = 132, radius = 14 } (rgba (255, 255, 255, 28));
      C.fillRoundRect c { x = 12, y = 156, w = 456, h = 132, radius = 14 } (rgba (255, 255, 255, 28));
      C.roundRect c { x = 12, y = 156, w = 456, h = 132, radius = 14 } (rgba (255, 255, 255, 90));

      (* one path, two fill rules *)
      C.fillPath c { rule = Raster.NonZero, antialias = true, contours = [star (82.0, 82.0)] }
        (rgba (235, 203, 139, 255));
      C.fillPath c { rule = Raster.EvenOdd, antialias = true, contours = [star (240.0, 82.0)] }
        (rgba (163, 190, 140, 255));

      (* sectors: three slices that share the disk, and a chord *)
      C.pieSlice c { cx = 398, cy = 78, r = 46, startAngle = 0.0, endAngle = 2.2 } (rgba (191, 97, 106, 255));
      C.pieSlice c { cx = 398, cy = 78, r = 46, startAngle = 2.2, endAngle = 4.6 } (rgba (94, 129, 172, 255));
      C.pieSlice c { cx = 398, cy = 78, r = 46, startAngle = 4.6, endAngle = 6.2831853 } (rgba (208, 135, 112, 255));
      C.chord c { cx = 398, cy = 78, r = 46, startAngle = 0.4, endAngle = 1.8 } (rgba (255, 255, 255, 70));
      C.circleAA c { cx = 398, cy = 78, r = 50 } ink;

      (* strokes: the three joins, then the three caps *)
      app (fn (dx, join, color) =>
             C.strokePolyline c (pen (11.0, Raster.ButtCap, join))
               [(34.0 + dx, 268.0), (64.0 + dx, 184.0), (94.0 + dx, 268.0)] color)
          [ (0.0, Raster.MiterJoin, rgba (136, 192, 208, 255))
          , (84.0, Raster.RoundJoin, rgba (129, 161, 193, 255))
          , (168.0, Raster.BevelJoin, rgba (180, 142, 173, 255)) ];
      app (fn (y, cap) =>
             (C.strokePolyline c (pen (13.0, cap, Raster.MiterJoin))
                [(312.0, y), (372.0, y)] (rgba (216, 222, 233, 200));
              C.lineAA c { x0 = 312, y0 = Real.round y, x1 = 372, y1 = Real.round y }
                (rgba (46, 52, 64, 255))))
          [(186.0, Raster.ButtCap), (222.0, Raster.RoundCap), (258.0, Raster.SquareCap)];

      (* a clip rectangle: the fan of lines stops at its edges *)
      C.setClip c { x = 392, y = 170, w = 62, h = 104 };
      app (fn i => C.lineAA c { x0 = 392, y0 = 274, x1 = 392 + 9 * i, y1 = 150 } ink)
          (List.tabulate (16, fn i => i));
      app (fn i => C.thickLine c { x0 = 380, y0 = 180 + 22 * i, x1 = 470, y1 = 200 + 22 * i, width = 5 }
                     (rgba (235, 203, 139, 110)))
          (List.tabulate (5, fn i => i));
      C.resetClip c;
      C.rect c { x = 391, y = 169, w = 64, h = 106 } (rgba (255, 255, 255, 90))
    end

  (* Background gradient, built straight into the pixel buffer. *)
  val background : Image.image =
    { width = width, height = height
    , data = Word8Vector.tabulate (4 * width * height, fn i =>
        let
          val y = (i div 4) div width
          fun mix (a, b) = Word8.fromInt (a + (b - a) * y div (height - 1))
        in
          case i mod 4 of
            0 => mix (46, 59)
          | 1 => mix (52, 66)
          | 2 => mix (64, 82)
          | _ => 0w255
        end) }
in
  val () =
    let
      val img = Raster.withCanvas background scene
      val os = BinIO.openOut "assets/paths.png"
    in
      BinIO.output (os, Image.encodePng img);
      BinIO.closeOut os;
      print "wrote assets/paths.png\n"
    end
end
