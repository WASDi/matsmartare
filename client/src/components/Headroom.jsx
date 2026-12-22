import { useEffect, useRef, useState } from 'react';

export default function Headroom({ children }) {
  const headerRef = useRef(null);
  const lastScrollY = useRef(0);
  const [height, setHeight] = useState(0);
  const [fixed, setFixed] = useState(false);
  const [hidden, setHidden] = useState(false);

  useEffect(() => {
    const header = headerRef.current;
    const updateHeight = () => setHeight(header.offsetHeight);
    const onScroll = () => {
      const current = window.scrollY;
      const previous = lastScrollY.current;

      setFixed(current > 0);
      if (current <= header.offsetHeight || current < previous) {
        setHidden(false);
      } else if (current > previous) {
        setHidden(true);
      }
      lastScrollY.current = current;
    };

    updateHeight();
    window.addEventListener('scroll', onScroll, { passive: true });
    window.addEventListener('resize', updateHeight);

    const observer = typeof ResizeObserver === 'undefined'
      ? null
      : new ResizeObserver(updateHeight);
    observer?.observe(header);

    return () => {
      window.removeEventListener('scroll', onScroll);
      window.removeEventListener('resize', updateHeight);
      observer?.disconnect();
    };
  }, []);

  const stateClass = !fixed
    ? 'headroom--unfixed'
    : hidden ? 'headroom--unpinned' : 'headroom--pinned';

  return (
    <div className="headroom-wrapper" style={{ height: height || undefined }}>
      <div
        ref={headerRef}
        className={`headroom ${stateClass}`}
        style={{
          position: fixed ? 'fixed' : 'relative',
          top: 0,
          left: 0,
          right: 0,
          zIndex: 1,
          transform: hidden ? 'translate3D(0, -100%, 0)' : 'translate3D(0, 0, 0)',
          transition: fixed ? 'transform .2s ease-in-out' : 'none',
        }}
      >
        {children}
      </div>
    </div>
  );
}
