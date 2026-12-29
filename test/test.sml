(* test.sml -- TDD spec for sml-raster.

   Tests use small blank images and assert EXACT pixel values via
   Image.getPixel at known coordinates. *)

structure Tests =
struct
  open Harness

  structure I = Image
  structure R = Raster

  fun b i = Word8.fromInt i

  (* color constructors *)
  fun rgba (r, g, bl, a) : I.rgba8 = { r = b r, g = b g, b = b bl, a = b a }
  val transparent = rgba (0, 0, 0, 0)
  val black  = rgba (0, 0, 0, 255)
  val white  = rgba (255, 255, 255, 255)
  val red    = rgba (255, 0, 0, 255)
  val green  = rgba (0, 255, 0, 255)
  val blue   = rgba (0, 0, 255, 255)

  (* readable pixel comparison (r,g,b,a as ints) *)
  fun pxStr ({ r, g, b = bl, a } : I.rgba8) =
    "(" ^ Int.toString (Word8.toInt r) ^ ","
        ^ Int.toString (Word8.toInt g) ^ ","
        ^ Int.toString (Word8.toInt bl) ^ ","
        ^ Int.toString (Word8.toInt a) ^ ")"

  fun eqPx (p : I.rgba8, q : I.rgba8) =
    #r p = #r q andalso #g p = #g q andalso #b p = #b q andalso #a p = #a q

  fun checkPixel name img (x, y) expected =
    let val actual = I.getPixel img (x, y)
    in if eqPx (expected, actual) then pass name
       else fail name ("at (" ^ Int.toString x ^ "," ^ Int.toString y ^ ") expected "
                       ^ pxStr expected ^ " got " ^ pxStr actual)
    end
  and pass name = check name true
  and fail name detail = check (name ^ " [" ^ detail ^ "]") false

  fun mk (w, h) = R.blank (w, h) transparent

  fun runAll () =
  let
  in
    section "blank";
    let val img = R.blank (8, 8) transparent
    in checkInt "blank width" (8, #width img);
       checkInt "blank height" (8, #height img);
       checkPixel "blank is transparent" img (0,0) transparent;
       checkPixel "blank is transparent (corner)" img (7,7) transparent
    end;

    section "setPixel";
    let val img = R.setPixel (mk (8,8)) (3,4) red
    in checkPixel "setPixel target" img (3,4) red;
       checkPixel "setPixel left neighbor untouched" img (2,4) transparent;
       checkPixel "setPixel right neighbor untouched" img (4,4) transparent;
       checkPixel "setPixel above untouched" img (3,3) transparent;
       checkPixel "setPixel below untouched" img (3,5) transparent
    end;

    section "setPixel clipping";
    let val base = mk (8,8)
        val img = R.setPixel base (~1, 4) red
        val img2 = R.setPixel img (8, 4) green
        val img3 = R.setPixel img2 (4, 99) blue
    in check "setPixel oob does not raise" true;
       checkPixel "setPixel oob no-op left" img3 (0,4) transparent;
       checkPixel "setPixel oob no-op corner" img3 (7,7) transparent
    end;

    section "line horizontal";
    let val img = R.line (mk (8,8)) { x0 = 1, y0 = 2, x1 = 5, y1 = 2 } white
    in checkPixel "hline start" img (1,2) white;
       checkPixel "hline mid"   img (3,2) white;
       checkPixel "hline end"   img (5,2) white;
       checkPixel "hline before start unset" img (0,2) transparent;
       checkPixel "hline after end unset" img (6,2) transparent;
       checkPixel "hline other row unset" img (3,3) transparent
    end;

    section "line vertical";
    let val img = R.line (mk (8,8)) { x0 = 4, y0 = 1, x1 = 4, y1 = 6 } white
    in checkPixel "vline start" img (4,1) white;
       checkPixel "vline mid"   img (4,3) white;
       checkPixel "vline end"   img (4,6) white;
       checkPixel "vline before unset" img (4,0) transparent;
       checkPixel "vline after unset" img (4,7) transparent
    end;

    section "line diagonal";
    let val img = R.line (mk (8,8)) { x0 = 0, y0 = 0, x1 = 4, y1 = 4 } white
    in checkPixel "diag (0,0)" img (0,0) white;
       checkPixel "diag (1,1)" img (1,1) white;
       checkPixel "diag (2,2)" img (2,2) white;
       checkPixel "diag (4,4)" img (4,4) white;
       checkPixel "diag off-line unset" img (0,4) transparent
    end;

    section "fillRect";
    let val img = R.fillRect (mk (8,8)) { x = 2, y = 2, w = 3, h = 2 } green
    in checkPixel "fillRect TL" img (2,2) green;
       checkPixel "fillRect TR" img (4,2) green;
       checkPixel "fillRect BL" img (2,3) green;
       checkPixel "fillRect BR" img (4,3) green;
       checkPixel "fillRect outside left" img (1,2) transparent;
       checkPixel "fillRect outside right" img (5,2) transparent;
       checkPixel "fillRect outside below" img (2,4) transparent
    end;

    section "rect outline";
    let val img = R.rect (mk (8,8)) { x = 1, y = 1, w = 4, h = 4 } blue
    in checkPixel "rect top-left corner" img (1,1) blue;
       checkPixel "rect top-right corner" img (4,1) blue;
       checkPixel "rect bottom-left corner" img (1,4) blue;
       checkPixel "rect bottom-right corner" img (4,4) blue;
       checkPixel "rect top edge" img (2,1) blue;
       checkPixel "rect left edge" img (1,2) blue;
       checkPixel "rect interior unset" img (2,2) transparent;
       checkPixel "rect interior unset 2" img (3,3) transparent
    end;

    section "fillCircle / circle";
    let val img = R.fillCircle (mk (16,16)) { cx = 8, cy = 8, r = 4 } red
    in checkPixel "fillCircle center" img (8,8) red;
       checkPixel "fillCircle near center" img (9,8) red;
       checkPixel "fillCircle inside radius" img (8,11) red;
       checkPixel "fillCircle far corner unset" img (0,0) transparent;
       checkPixel "fillCircle outside radius unset" img (8,14) transparent
    end;
    let val img = R.circle (mk (16,16)) { cx = 8, cy = 8, r = 4 } red
    in checkPixel "circle east point" img (12,8) red;
       checkPixel "circle west point" img (4,8) red;
       checkPixel "circle north point" img (8,4) red;
       checkPixel "circle south point" img (8,12) red;
       checkPixel "circle center unset (outline only)" img (8,8) transparent
    end;

    section "ellipse outline";
    let
      val cx = 12 and cy = 12 and rx = 8 and ry = 5
      val img = R.ellipse (mk (25,25)) { cx = cx, cy = cy, rx = rx, ry = ry } red
      (* symmetry about x = cx and y = cy across the whole framebuffer *)
      fun symmetric () =
        let
          fun loopY y =
            if y >= 25 then true
            else
              let
                fun loopX x =
                  if x >= 25 then true
                  else
                    eqPx (I.getPixel img (x, y), I.getPixel img (2*cx - x, y))
                    andalso eqPx (I.getPixel img (x, y), I.getPixel img (x, 2*cy - y))
                    andalso loopX (x + 1)
              in loopX 0 andalso loopY (y + 1) end
        in loopY 0 end
    in
      checkPixel "ellipse east extreme" img (cx+rx, cy) red;
      checkPixel "ellipse west extreme" img (cx-rx, cy) red;
      checkPixel "ellipse north extreme" img (cx, cy-ry) red;
      checkPixel "ellipse south extreme" img (cx, cy+ry) red;
      checkPixel "ellipse center unset (outline only)" img (cx, cy) transparent;
      checkPixel "ellipse far corner unset" img (0,0) transparent;
      check "ellipse is symmetric about both axes" (symmetric ())
    end;

    section "fillEllipse";
    let
      val cx = 12 and cy = 12 and rx = 8 and ry = 5
      val img = R.fillEllipse (mk (25,25)) { cx = cx, cy = cy, rx = rx, ry = ry } green
    in
      checkPixel "fillEllipse center" img (cx, cy) green;
      checkPixel "fillEllipse interior" img (cx+4, cy+1) green;
      checkPixel "fillEllipse east extreme" img (cx+rx, cy) green;
      checkPixel "fillEllipse north extreme" img (cx, cy-ry) green;
      checkPixel "fillEllipse just past east extreme unset" img (cx+rx+1, cy) transparent;
      checkPixel "fillEllipse far corner unset" img (0,0) transparent
    end;

    section "arc";
    let
      val cx = 12 and cy = 12 and r = 8
      val circ = R.circle (mk (25,25)) { cx = cx, cy = cy, r = r } blue
      val full = R.arc (mk (25,25))
                   { cx = cx, cy = cy, r = r, startAngle = 0.0, endAngle = 2.0 * Math.pi } blue
      val half = R.arc (mk (25,25))
                   { cx = cx, cy = cy, r = r, startAngle = 0.0, endAngle = Math.pi } blue
    in
      check "full-turn arc equals circle primitive" (#data full = #data circ);
      checkPixel "half arc covers +y semicircle" half (cx, cy+r) blue;
      checkPixel "half arc excludes -y semicircle" half (cx, cy-r) transparent;
      checkPixel "half arc start endpoint set" half (cx+r, cy) blue;
      check "arc off-screen center does not raise"
        (let val _ = R.arc (mk (4,4))
                        { cx = ~5, cy = ~5, r = 3, startAngle = 0.0, endAngle = 1.0 } blue
         in true end)
    end;

    section "triangle outline";
    let val img = R.triangle (mk (8,8)) ((0,0),(6,0),(0,6)) white
    in checkPixel "triangle vertex A" img (0,0) white;
       checkPixel "triangle vertex B" img (6,0) white;
       checkPixel "triangle vertex C" img (0,6) white;
       checkPixel "triangle top edge mid" img (3,0) white;
       checkPixel "triangle left edge mid" img (0,3) white;
       checkPixel "triangle interior unset" img (1,1) transparent
    end;

    section "fillTriangle";
    let val img = R.fillTriangle (mk (8,8)) ((1,1),(6,1),(1,6)) green
    in checkPixel "fillTriangle interior" img (2,2) green;
       checkPixel "fillTriangle near right-angle" img (2,3) green;
       checkPixel "fillTriangle vertex" img (1,1) green;
       checkPixel "fillTriangle exterior (above)" img (4,0) transparent;
       checkPixel "fillTriangle exterior (beyond hypotenuse)" img (6,6) transparent
    end;

    section "polyline";
    let val img = R.polyline (mk (8,8)) [(0,0),(0,3),(3,3)] white
    in checkPixel "polyline p0" img (0,0) white;
       checkPixel "polyline corner" img (0,3) white;
       checkPixel "polyline p2" img (3,3) white;
       checkPixel "polyline mid seg1" img (0,1) white;
       checkPixel "polyline mid seg2" img (2,3) white;
       checkPixel "polyline off-path unset" img (3,0) transparent
    end;

    section "fillPolygon";
    let val img = R.fillPolygon (mk (8,8)) [(1,1),(6,1),(6,6),(1,6)] blue
    in checkPixel "fillPolygon interior" img (3,3) blue;
       checkPixel "fillPolygon edge area" img (1,1) blue;
       checkPixel "fillPolygon outside" img (0,0) transparent;
       checkPixel "fillPolygon outside 2" img (7,7) transparent
    end;

    section "blendPixel";
    (* background opaque red, blend half-alpha white over it.
       a = 128. out = (src*128 + dst*(255-128) + 127) div 255
       R: (255*128 + 255*127 + 127) div 255 = (32640+32385+127)/255 = 65152/255 = 255
       G: (255*128 + 0*127 + 127) div 255 = (32640+127)/255 = 32767/255 = 128
       B: same as G = 128
       A: source-over onto an opaque pixel stays opaque: 128 + 127 = 255 *)
    let val bg = R.fillRect (mk (4,4)) { x=0,y=0,w=4,h=4 } red
        val img = R.blendPixel bg (1,1) (rgba (255,255,255,128))
    in checkPixel "blendPixel half white over red" img (1,1) (rgba (255,128,128,255));
       checkPixel "blendPixel neighbor unchanged" img (0,1) red
    end;
    (* opaque blend (a=255) overwrites *)
    let val bg = R.fillRect (mk (4,4)) { x=0,y=0,w=4,h=4 } red
        val img = R.blendPixel bg (2,2) green
    in checkPixel "blendPixel opaque overwrites" img (2,2) green
    end;
    (* fully transparent blend (a=0) leaves dst *)
    let val bg = R.fillRect (mk (4,4)) { x=0,y=0,w=4,h=4 } red
        val img = R.blendPixel bg (2,2) (rgba (0,255,0,0))
    in checkPixel "blendPixel transparent no change" img (2,2) red
    end;

    (* over a transparent destination only the source color counts *)
    let val img = R.blendPixel (mk (2,2)) (0,0) (rgba (255,255,255,128))
    in checkPixel "blendPixel over transparent keeps source" img (0,0) (rgba (255,255,255,128))
    end;
    (* a = 128, da = 128: ao = 128*255 + 128*127 = 48896;
       R: (200*32640 + 100*16256 + 24448) div 48896 = 167; A: 192 *)
    let val bg = R.blank (1,1) (rgba (100,100,100,128))
        val img = R.blendPixel bg (0,0) (rgba (200,200,200,128))
    in checkPixel "blendPixel half over half" img (0,0) (rgba (167,167,167,192))
    end;
    let val bg = R.blank (1,1) (rgba (10,20,30,0))
        val img = R.blendPixel bg (0,0) (rgba (1,2,3,0))
    in checkPixel "blendPixel transparent over transparent no change" img (0,0) (rgba (10,20,30,0))
    end;

    section "blit";
    let val src = R.fillRect (mk (3,3)) { x=0,y=0,w=3,h=3 } green
        val dst = mk (8,8)
        val img = R.blit dst { dst = (2,2), src = src }
    in checkPixel "blit TL" img (2,2) green;
       checkPixel "blit BR" img (4,4) green;
       checkPixel "blit outside before" img (1,2) transparent;
       checkPixel "blit outside after" img (5,5) transparent
    end;
    (* blit clipped at edge *)
    let val src = R.fillRect (mk (3,3)) { x=0,y=0,w=3,h=3 } green
        val dst = mk (8,8)
        val img = R.blit dst { dst = (6,6), src = src }
    in check "blit at edge does not raise" true;
       checkPixel "blit clipped visible" img (6,6) green;
       checkPixel "blit clipped visible corner" img (7,7) green
    end;
    (* blit at negative offset clips *)
    let val src = R.fillRect (mk (3,3)) { x=0,y=0,w=3,h=3 } green
        val dst = mk (8,8)
        val img = R.blit dst { dst = (~1,~1), src = src }
    in check "blit neg offset does not raise" true;
       checkPixel "blit neg offset visible part" img (0,0) green;
       checkPixel "blit neg offset visible part 2" img (1,1) green
    end;

    let
      (* [pixel count, min x, max x, min y, max y] of what was drawn, or [~1] if
         drawing raised *)
      fun extent draw =
        let
          val img : I.image = draw ()
          fun go (i, acc as (n, x0, x1, y0, y1)) =
            if i >= #width img * #height img then [n, x0, x1, y0, y1]
            else
              let val x = i mod #width img and y = i div #width img
              in go (i + 1,
                     if #a (I.getPixel img (x, y)) = 0w0 then acc
                     else (n + 1, Int.min (x0, x), Int.max (x1, x),
                           Int.min (y0, y), Int.max (y1, y)))
              end
        in go (0, (0, 9999, ~1, 9999, ~1)) end
        handle _ => [~1]
      fun same (f : unit -> I.image, g : unit -> I.image) =
        (#data (f ()) = #data (g ())) handle _ => false
      fun covers (f : I.image, g : I.image) =   (* every pixel of g is in f *)
        let fun go i = i < 0 orelse
              ((Word8Vector.sub (#data g, i) = 0w0
                orelse Word8Vector.sub (#data f, i) <> 0w0) andalso go (i - 4))
        in go (Word8Vector.length (#data g) - 1) end
      val none = [0, 9999, ~1, 9999, ~1]
      val maxI = 1073741823 + 1073741824
      val minI = ~maxI - 1
      val m84 = mk (8, 4)
    in
      section "large radii";
      checkIntList "ellipse r=216" ([1220, 34, 466, 34, 466],
        extent (fn () => R.ellipse (mk (500,500)) {cx=250, cy=250, rx=216, ry=216} red));
      checkIntList "fillEllipse r=216" ([147137, 34, 466, 34, 466],
        extent (fn () => R.fillEllipse (mk (500,500)) {cx=250, cy=250, rx=216, ry=216} red));
      checkIntList "ellipse r=1024, partly visible" ([500, 393, 424, 0, 499],
        extent (fn () => R.ellipse (mk (500,500)) {cx= ~600, cy=250, rx=1024, ry=1024} red));
      checkIntList "ellipse r=5000, tip on canvas" ([4, 7, 7, 0, 3],
        extent (fn () => R.ellipse m84 {cx= ~4993, cy=2, rx=5000, ry=5000} red));
      checkIntList "fillEllipse r=5000 covers canvas" ([32, 0, 7, 0, 3],
        extent (fn () => R.fillEllipse m84 {cx=0, cy=0, rx=5000, ry=5000} red));

      section "flat ellipses";
      checkIntList "ellipse 20x1 reaches both tips" ([76, 10, 50, 4, 6],
        extent (fn () => R.ellipse (mk (60,11)) {cx=30, cy=5, rx=20, ry=1} red));
      checkIntList "fillEllipse 20x1 reaches both tips" ([111, 10, 50, 4, 6],
        extent (fn () => R.fillEllipse (mk (60,11)) {cx=30, cy=5, rx=20, ry=1} red));
      checkIntList "ellipse 5x0 is a row" ([11, 25, 35, 5, 5],
        extent (fn () => R.ellipse (mk (60,11)) {cx=30, cy=5, rx=5, ry=0} red));
      checkIntList "ellipse 0x5 is a column" ([11, 30, 30, 0, 10],
        extent (fn () => R.ellipse (mk (60,11)) {cx=30, cy=5, rx=0, ry=5} red));
      check "every ellipse up to 40x40 spans its radii"
        (List.all (fn rx => List.all (fn ry =>
             let val e = {cx=41, cy=41, rx=rx, ry=ry}
                 val out = R.ellipse (mk (83,83)) e red
                 val full = R.fillEllipse (mk (83,83)) e red
             in tl (extent (fn () => out)) = [41-rx, 41+rx, 41-ry, 41+ry]
                andalso tl (extent (fn () => full)) = [41-rx, 41+rx, 41-ry, 41+ry]
                andalso covers (full, out)
             end)
           (List.tabulate (11, fn i => 4 * i))) (List.tabulate (41, fn i => i)));

      section "filled polygons contain their outline";
      checkIntList "square 0..10 is 11x11" ([121, 0, 10, 0, 10],
        extent (fn () => R.fillPolygon (mk (20,20)) [(0,0),(10,0),(10,10),(0,10)] red));
      checkIntList "zero-height polygon is a row" ([9, 1, 9, 3, 3],
        extent (fn () => R.fillPolygon (mk (20,20)) [(1,3),(9,3)] red));
      checkIntList "single point draws nothing" (none,
        extent (fn () => R.fillPolygon (mk (20,20)) [(1,3)] red));
      checkPixel "fillTriangle bottom vertex"
        (R.fillTriangle (mk (8,8)) ((1,1),(6,1),(1,6)) green) (1,6) green;
      checkPixel "even-odd hole stays empty"
        (R.fillPolygon (mk (20,20))
           [(0,0),(12,0),(12,12),(0,12),(0,0),(4,4),(8,4),(8,8),(4,8),(4,4)] red)
        (6,6) transparent;
      let
        val tris = [((1,1),(6,1),(1,6)), ((0,0),(19,7),(5,18)), ((3,19),(11,2),(12,17)),
                    ((~5,4),(25,9),(8,30)), ((2,2),(15,3),(4,3))]
        fun fill t = R.fillTriangle (mk (20,20)) t red
      in
        check "fillTriangle covers triangle"
          (List.all (fn t => covers (fill t, R.triangle (mk (20,20)) t red)) tris);
        check "fillTriangle ignores vertex order"
          (List.all (fn (a, b, c) => same (fn () => fill (a, b, c), fn () => fill (c, b, a))) tris)
      end;
      check "line does not depend on direction"
        (List.all (fn (x, y) =>
             same (fn () => R.line (mk (20,20)) {x0=9, y0=9, x1=x, y1=y} red,
                   fn () => R.line (mk (20,20)) {x0=x, y0=y, x1=9, y1=9} red))
           [(11,10), (7,10), (10,11), (10,5), (0,4), (19,14), (9,0), (0,9), (13,13)]);

      section "clipping of huge shapes";
      (* A clipped line shows the same pixels as the matching part of the whole
         line on a larger canvas. *)
      check "clipped line keeps its pixels"
        (List.all (fn (x0, y0, x1, y1) =>
             let val whole = R.line (mk (60,60)) {x0=x0+20, y0=y0+20, x1=x1+20, y1=y1+20} red
             in same (fn () => R.line (mk (20,20)) {x0=x0, y0=y0, x1=x1, y1=y1} red,
                      fn () => R.blit (mk (20,20)) {dst=(~20,~20), src=whole})
             end)
           [(~20,~7,39,31), (~20,31,39,~7), (~3,~20,14,39), (14,~20,~3,39),
            (~20,5,39,6), (5,39,6,~20), (~20,~20,39,39), (~20,30,5,39)]);
      checkIntList "line across the whole int range" ([4, 0, 3, 0, 3],
        extent (fn () => R.line m84 {x0=minI, y0=minI, x1=maxI, y1=maxI} red));
      checkIntList "polygon edges longer than 46340" ([36, 0, 7, 0, 7],
        extent (fn () => R.fillPolygon (mk (8,8)) [(0,0),(50000,50000),(0,50000)] red));
      checkIntList "polygon over the whole int range" ([32, 0, 7, 0, 3],
        extent (fn () => R.fillPolygon m84 [(minI,minI),(maxI,minI),(maxI,maxI),(minI,maxI)] red));
      checkIntList "rect past maxInt" (none,
        extent (fn () => R.rect m84 {x=maxI, y=maxI, w=maxI, h=maxI} red));
      checkIntList "circle beyond minInt" (none,
        extent (fn () => R.fillCircle m84 {cx=minI, cy=minI, r=3} red));
      checkIntList "blit past maxInt" (none,
        extent (fn () => R.blit m84 {dst=(maxI, minI), src=R.blank (3,3) green}));
      checkIntList "fillCircle covering the canvas" ([32, 0, 7, 0, 3],
        extent (fn () => R.fillCircle m84 {cx=0, cy=0, r=100000} red));
      checkIntList "off-canvas fillEllipse" (none,
        extent (fn () => R.fillEllipse m84 {cx=maxI, cy=0, rx=1000000000, ry=1000000000} red));

      section "inconsistent image records";
      let
        val short = {width=8, height=8, data=Word8Vector.fromList []}
        fun rejects f = (ignore (f () : I.image); false) handle I.Image _ => true | _ => false
      in
        check "short data rejected" (rejects (fn () => R.setPixel short (0,0) red));
        check "short data rejected when nothing is drawn"
          (rejects (fn () => R.setPixel short (99,99) red));
        check "short blit source rejected"
          (rejects (fn () => R.blit m84 {dst=(0,0), src=short}));
        check "huge claimed size rejected"
          (rejects (fn () => R.setPixel {width=maxI, height=maxI, data= #data short} (0,0) red))
      end;

      section "huge fills finish";
      checkIntList "fillRect 10^6 x 10^6" ([32, 0, 7, 0, 3],
        extent (fn () => R.fillRect m84 {x=0, y=0, w=1000000, h=1000000} red));
      checkIntList "fillRect over the whole int range" ([32, 0, 7, 0, 3],
        extent (fn () => R.fillRect m84 {x= ~maxI div 2, y= ~maxI div 2, w=maxI, h=maxI} red))
    end;

    ()
  end

  fun run () = (reset (); runAll (); Harness.run ())
end
