// Coordinates follow the 720 × 2160 botanical print.
(() => {
  const canvas = document.querySelector('.fungi canvas')
  const motion = matchMedia('(min-width: 1440px) and (prefers-reduced-motion: no-preference)')
  const tau = Math.PI * 2
  const particles = Array.from({length: 144}, (_, i) => ({
    phase: Math.random(), speed: 0.06 + Math.random() * 0.07,
    radius: 1.4 + Math.random() * 3.6, side: i % 2 ? 1 : -1,
    spread: Math.random(), angle: tau * Math.random()
  }))
  let ctx, frame, last = 0, time = 0

  function light(x, y, radius, color, alpha) {
    const glow = ctx.createRadialGradient(x, y, 0, x, y, radius)
    glow.addColorStop(0, color)
    glow.addColorStop(1, 'transparent')
    ctx.globalAlpha = alpha
    ctx.fillStyle = glow
    ctx.fillRect(x - radius, y - radius, 2 * radius, 2 * radius)
  }

  function spark(x, y, r, color, alpha) {
    light(x, y, r * 5, color, alpha * 0.75)
    light(x, y, r * 1.35, '#fffdeb', alpha)
  }

  function draw(now) {
    frame = requestAnimationFrame(draw)
    if (now - last < 32) return
    time += Math.min(now - last, 80) / 1000
    last = now
    ctx.clearRect(0, 0, 720, 2160)
    const pulse = Math.sin(time * 1.7)
    light(344, 230, 210, '#ffab28', .19 + .1 * pulse)
    light(254, 1030, 176, '#b276ff', .18 - .1 * pulse)
    light(355, 1680, 204, '#ff8418', .16 + .09 * pulse)

    // Project a rotating disc onto the print's tilted ellipse.
    ctx.save()
    ctx.translate(355, 778)
    ctx.rotate(-.397)
    ctx.save()
    ctx.scale(1, .21)
    light(0, 0, 304, '#ff198b', .38 + .16 * pulse)
    ctx.restore()
    for (let i = 0; i < 3; i++) {
      for (let j = 0; j < 32; j++) {
        const a = time * 1.12 + i * tau / 3 - j * .019
        const depth = Math.sin(a)
        const x = 221 * Math.cos(a), y = 29 * depth
        if (depth < 0 && Math.abs(x) < 32) continue
        spark(x, y, (4 + depth * 1.5) * (1 - j / 38),
          i === 0 ? '#65ffff' : '#ff36ab', (1 - j / 32) * (.72 + .28 * depth))
      }
    }
    ctx.restore()

    for (const p of particles) {
      const u = (p.phase + time * p.speed) % 1
      const a = p.angle + u * tau * 1.4
      const radius = (80 + 206 * p.spread) * (1 - .62 * u)
      const x = 355 + radius * Math.cos(a)
      const y = 778 + (1 - u) * (p.side > 0 ? 920 : -529)
        + 42 * Math.sin(a) - (x - 355) * .41 * u
      const depth = .68 + .32 * Math.sin(a)
      spark(x, y, p.radius * depth, u > .8 ? '#ff47bf' :
        p.side > 0 ? '#ffb327' : '#39ffef', Math.sin(Math.PI * u) * depth)
    }
  }

  function sync() {
    cancelAnimationFrame(frame)
    if (!motion.matches || document.hidden) {
      ctx?.clearRect(0, 0, 720, 2160)
      return
    }
    canvas.width = 720
    canvas.height = 2160
    ctx = canvas.getContext('2d')
    if (!ctx) return
    ctx.globalCompositeOperation = 'lighter'
    frame = requestAnimationFrame(draw)
  }
  motion.addEventListener('change', sync)
  document.addEventListener('visibilitychange', sync)
  sync()
})()
