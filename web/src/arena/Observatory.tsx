import { memo, useEffect, useMemo, useRef } from 'react';
import { type Camera, drawStone, flameStyle, inlayStyle, planeStyle, stageShape } from './projection';
import { attachFlames } from './flames';

// Keep the PNG as the source. Rebuild here with google/jpegli@c7d342c (42.46 dB RGB PSNR).
// cjpegli Bluehour-plane.png Bluehour-plane.jpg -q 92 -p 0 --chroma_subsampling=444 --noadaptive_quantization
const texture = new URL('./Bluehour-plane.jpg', import.meta.url).href;

export const Observatory = memo(function Observatory({
  camera,
  animate,
}: {
  camera: Camera;
  animate: boolean;
}) {
  const layout = useMemo(() => stageShape(camera), [camera]);
  const slate = useRef<HTMLCanvasElement>(null),
    image = useRef<HTMLImageElement>(null);
  const west = useRef<HTMLCanvasElement>(null),
    east = useRef<HTMLCanvasElement>(null);
  const fire = useRef<ReturnType<typeof attachFlames>>(null);
  function paint() {
    if (slate.current && image.current) drawStone(slate.current, image.current, layout);
  }
  useEffect(() => {
    paint();
  }, [layout]);
  useEffect(() => {
    if (fire.current) fire.current.update(layout, animate);
    else if (west.current && east.current)
      fire.current = attachFlames(west.current, east.current, layout, animate);
  }, [layout, animate]);
  useEffect(
    () => () => {
      fire.current?.dispose();
      fire.current = null;
    },
    [],
  );
  return (
    <>
      <div className="scene" aria-hidden="true">
        <img ref={image} src={texture} hidden alt="" onLoad={paint} />
        <canvas ref={slate} id="slate" />
        <div id="inlayPlane" style={planeStyle(camera)}>
          <svg
            id="inlay"
            style={inlayStyle(camera)}
            viewBox="-600 -600 1200 1200"
            fill="none"
            xmlns="http://www.w3.org/2000/svg"
          >
            <defs>
              <linearGradient id="bronze" x1="0" x2=".95" y1=".25" y2=".74">
                <stop stopColor="#876239" />
                <stop offset=".09" stopColor="#eab96e" />
                <stop offset=".20" stopColor="#f8d397" />
                <stop offset=".33" stopColor="#8f6737" />
                <stop offset=".54" stopColor="#bc9258" />
                <stop offset=".75" stopColor="#694927" />
                <stop offset=".93" stopColor="#c89f6c" />
                <stop offset="1" stopColor="#c28c40" />
              </linearGradient>
              <g id="engraving">
                <circle r="585" />
                <circle r="555" />
                <circle r="526" />
              </g>
            </defs>
            <use href="#engraving" stroke="#031419" strokeWidth="3.4" opacity=".43" />
            <use href="#engraving" stroke="url(#bronze)" strokeWidth="1.85" opacity=".53" />
            <use
              href="#engraving"
              stroke="#fff4c7"
              strokeWidth=".58"
              transform="translate(0 -.75)"
              opacity=".18"
            />
          </svg>
        </div>
        <div className="shading" />
        <canvas className="torch" ref={west} style={flameStyle(layout, true)} width="408" height="400" />
        <canvas className="torch" ref={east} style={flameStyle(layout, false)} width="408" height="400" />
      </div>
      <div className="rule" />
    </>
  );
});
