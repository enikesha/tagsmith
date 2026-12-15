#!/usr/bin/env python3
"""Zero-dependency pure-Python SVG chart generator for Tagsmith performance benchmarks."""

from __future__ import annotations

from html import escape
import math
from pathlib import Path

ENGINES = [
    ("tagsmith", "Tagsmith (SBCL)", "#2563eb"),
    ("taglib", "TagLib C++", "#059669"),
    ("mutagen", "Mutagen (Python)", "#d97706"),
]

FONT = "-apple-system, BlinkMacSystemFont, 'Segoe UI', Helvetica, Arial, sans-serif"
MONO = "ui-monospace, SFMono-Regular, 'SF Mono', Menlo, Consolas, monospace"


def fmt_latency_ms(ms: float) -> str:
    if ms < 0.1:
        return f"{ms * 1000:.0f} µs"
    if ms < 1.0:
        return f"{ms * 1000:.0f} µs"
    if ms < 10.0:
        return f"{ms:.2f} ms"
    if ms < 100.0:
        return f"{ms:.1f} ms"
    return f"{ms:.0f} ms"


def fmt_total_ms(ms: float) -> str:
    if ms < 10.0:
        return f"{ms:.2f} ms"
    if ms < 1000.0:
        return f"{ms:.0f} ms"
    return f"{ms / 1000.0:.2f} s"


def _log_ticks(vmin: float, vmax: float) -> list[float]:
    pmin = math.floor(math.log10(max(vmin, 1e-4)))
    pmax = math.ceil(math.log10(max(vmax, 1e-3)))
    ticks = []
    for p in range(pmin, pmax + 1):
        ticks.append(10.0 ** p)
    return ticks


def render_grouped_hbar_svg(
    title: str,
    subtitle: str,
    categories: list[str],
    series: dict[str, list[float]],
    out_path: Path,
    *,
    unit_label: str = "Median latency per file (lower is better)",
    log_scale: bool = True,
    value_formatter=fmt_latency_ms,
    width: int = 920,
    engine_labels: dict[str, str] | None = None,
    highlight_last: bool = True,
) -> None:
    """Render a clean grouped horizontal bar chart (3 engines per category)."""
    labels = {k: (engine_labels or {}).get(k, lbl) for k, lbl, _ in ENGINES}
    pad_l = 128
    pad_r = 96
    pad_t = 92
    pad_b = 58
    bar_h = 15
    bar_gap = 4
    group_h = len(ENGINES) * bar_h + (len(ENGINES) - 1) * bar_gap
    group_gap = 18

    plot_w = width - pad_l - pad_r
    plot_h = len(categories) * group_h + max(0, len(categories) - 1) * group_gap
    height = pad_t + plot_h + pad_b

    all_vals = [v for vals in series.values() for v in vals if v > 0]
    if not all_vals:
        all_vals = [1.0]
    vmin = min(all_vals)
    vmax = max(all_vals)

    if log_scale:
        log_min = math.floor(math.log10(vmin * 0.7))
        log_max = math.ceil(math.log10(vmax * 1.4))
        if log_max <= log_min:
            log_max = log_min + 1
        ticks = [10.0 ** p for p in range(log_min, log_max + 1)]

        def x_of(val: float) -> float:
            clamped = max(val, 10.0 ** log_min)
            frac = (math.log10(clamped) - log_min) / (log_max - log_min)
            return pad_l + max(0.0, min(1.0, frac)) * plot_w
    else:
        ceil_max = vmax * 1.15
        step = 10 ** math.floor(math.log10(max(ceil_max / 5.0, 1e-6)))
        for mult in (1, 2, 5, 10):
            if ceil_max / (step * mult) <= 6:
                step *= mult
                break
        n_ticks = max(2, math.ceil(ceil_max / step))
        axis_max = step * n_ticks
        ticks = [step * i for i in range(n_ticks + 1)]

        def x_of(val: float) -> float:
            return pad_l + max(0.0, min(1.0, val / axis_max)) * plot_w

    parts: list[str] = [
        f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {width} {height}" '
        f'width="{width}" height="{height}" role="img" aria-label="{escape(title)}">',
        f'<rect x="1" y="1" width="{width - 2}" height="{height - 2}" rx="10" '
        f'fill="#ffffff" stroke="#e2e8f0" stroke-width="1.5"/>',
        # Header
        f'<text x="24" y="34" font-family="{FONT}" font-size="17" font-weight="700" fill="#0f172a">{escape(title)}</text>',
        f'<text x="24" y="54" font-family="{FONT}" font-size="12" fill="#475569">{escape(subtitle)}</text>',
    ]

    # Legend (top-right or under subtitle)
    lx = 24
    ly = 74
    for key, _, color in ENGINES:
        lbl = labels[key]
        parts.append(f'<rect x="{lx}" y="{ly - 10}" width="12" height="12" rx="3" fill="{color}"/>')
        parts.append(f'<text x="{lx + 18}" y="{ly}" font-family="{FONT}" font-size="12" font-weight="600" fill="#1e293b">{escape(lbl)}</text>')
        lx += 18 + len(lbl) * 7.2 + 22

    # Gridlines & X-axis labels
    for tick in ticks:
        tx = x_of(tick)
        parts.append(
            f'<line x1="{tx:.1f}" y1="{pad_t - 6}" x2="{tx:.1f}" y2="{pad_t + plot_h + 4}" '
            f'stroke="#e2e8f0" stroke-width="1" stroke-dasharray="3,3"/>'
        )
        tlabel = value_formatter(tick) if tick > 0 else "0"
        parts.append(
            f'<text x="{tx:.1f}" y="{pad_t + plot_h + 22}" text-anchor="middle" '
            f'font-family="{MONO}" font-size="11" fill="#64748b">{escape(tlabel)}</text>'
        )

    # Baseline axis
    parts.append(
        f'<line x1="{pad_l}" y1="{pad_t - 6}" x2="{pad_l}" y2="{pad_t + plot_h + 4}" '
        f'stroke="#94a3b8" stroke-width="1.2"/>'
    )

    # Category groups
    for idx, cat in enumerate(categories):
        gy = pad_t + idx * (group_h + group_gap)
        is_summary = highlight_last and idx == len(categories) - 1
        if is_summary:
            parts.append(
                f'<rect x="14" y="{gy - 7}" width="{width - 28}" height="{group_h + 14}" rx="6" '
                f'fill="#f8fafc" stroke="#cbd5e1" stroke-width="1"/>'
            )
        cy = gy + group_h / 2 + 4
        weight = "700" if is_summary else "600"
        cat_color = "#0f172a" if is_summary else "#334155"
        parts.append(
            f'<text x="{pad_l - 12}" y="{cy:.1f}" text-anchor="end" font-family="{FONT}" '
            f'font-size="12.5" font-weight="{weight}" fill="{cat_color}">{escape(cat)}</text>'
        )
        for e_idx, (key, _, color) in enumerate(ENGINES):
            val = series[key][idx]
            by = gy + e_idx * (bar_h + bar_gap)
            bx = x_of(val)
            bw = max(3.0, bx - pad_l)
            parts.append(
                f'<rect x="{pad_l}" y="{by}" width="{bw:.1f}" height="{bar_h}" rx="3" fill="{color}" opacity="0.92"/>'
            )
            parts.append(
                f'<text x="{pad_l + bw + 7:.1f}" y="{by + bar_h - 3.5:.1f}" font-family="{MONO}" '
                f'font-size="11" font-weight="600" fill="#1e293b">{escape(value_formatter(val))}</text>'
            )

    # X-axis title
    parts.append(
        f'<text x="{pad_l + plot_w / 2:.1f}" y="{height - 14}" text-anchor="middle" '
        f'font-family="{FONT}" font-size="11.5" fill="#475569">{escape(unit_label)}</text>'
    )
    parts.append("</svg>")
    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text("\n".join(parts) + "\n", encoding="utf-8")


def render_side_by_side_hbar_svg(
    title: str,
    subtitle: str,
    categories: list[str],
    left_title: str,
    left_series: dict[str, list[float]],
    right_title: str,
    right_series: dict[str, list[float]],
    out_path: Path,
    *,
    engine_labels: dict[str, str] | None = None,
    width: int = 1040,
) -> None:
    """Two-panel horizontal grouped bar chart (e.g., Batch Edit vs Cover Replacement by format)."""
    labels = {k: (engine_labels or {}).get(k, lbl) for k, lbl, _ in ENGINES}
    pad_t = 116
    pad_b = 54
    label_w = 92
    panel_gap = 56
    val_pad = 64
    panel_w = (width - 24 - label_w - panel_gap - 24) / 2.0
    bar_area_w = panel_w - val_pad

    bar_h = 13
    bar_gap = 3
    group_h = len(ENGINES) * bar_h + (len(ENGINES) - 1) * bar_gap
    group_gap = 15
    plot_h = len(categories) * group_h + max(0, len(categories) - 1) * group_gap
    height = pad_t + plot_h + pad_b

    parts: list[str] = [
        f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {width} {height}" '
        f'width="{width}" height="{height}" role="img" aria-label="{escape(title)}">',
        f'<rect x="1" y="1" width="{width - 2}" height="{height - 2}" rx="10" '
        f'fill="#ffffff" stroke="#e2e8f0" stroke-width="1.5"/>',
        f'<text x="24" y="34" font-family="{FONT}" font-size="17" font-weight="700" fill="#0f172a">{escape(title)}</text>',
        f'<text x="24" y="54" font-family="{FONT}" font-size="12" fill="#475569">{escape(subtitle)}</text>',
    ]

    # Legend
    lx = 24
    ly = 74
    for key, _, color in ENGINES:
        lbl = labels[key]
        parts.append(f'<rect x="{lx}" y="{ly - 10}" width="12" height="12" rx="3" fill="{color}"/>')
        parts.append(f'<text x="{lx + 18}" y="{ly}" font-family="{FONT}" font-size="12" font-weight="600" fill="#1e293b">{escape(lbl)}</text>')
        lx += 18 + len(lbl) * 7.2 + 22

    # Category labels on far left
    for idx, cat in enumerate(categories):
        gy = pad_t + idx * (group_h + group_gap)
        is_summary = idx == len(categories) - 1
        if is_summary:
            parts.append(
                f'<rect x="14" y="{gy - 6}" width="{width - 28}" height="{group_h + 12}" rx="6" '
                f'fill="#f8fafc" stroke="#cbd5e1" stroke-width="1"/>'
            )
        cy = gy + group_h / 2 + 4
        weight = "700" if is_summary else "600"
        parts.append(
            f'<text x="{24 + label_w - 10}" y="{cy:.1f}" text-anchor="end" font-family="{FONT}" '
            f'font-size="12" font-weight="{weight}" fill="#0f172a">{escape(cat)}</text>'
        )

    panels = [
        (24 + label_w, left_title, left_series),
        (24 + label_w + panel_w + panel_gap, right_title, right_series),
    ]

    for x0, ptitle, pseries in panels:
        parts.append(
            f'<text x="{x0}" y="{pad_t - 16}" font-family="{FONT}" font-size="13" font-weight="700" fill="#1e293b">{escape(ptitle)}</text>'
        )
        vals = [v for vs in pseries.values() for v in vs if v > 0]
        vmin = min(vals) if vals else 0.1
        vmax = max(vals) if vals else 10.0
        log_min = math.floor(math.log10(vmin * 0.6))
        log_max = math.ceil(math.log10(vmax * 1.4))
        if log_max <= log_min:
            log_max = log_min + 1
        ticks = [10.0 ** p for p in range(log_min, log_max + 1)]

        def x_of(val: float, _x0=x0, _lmin=log_min, _lmax=log_max) -> float:
            clamped = max(val, 10.0 ** _lmin)
            frac = (math.log10(clamped) - _lmin) / (_lmax - _lmin)
            return _x0 + max(0.0, min(1.0, frac)) * bar_area_w

        for tick in ticks:
            tx = x_of(tick)
            parts.append(
                f'<line x1="{tx:.1f}" y1="{pad_t - 4}" x2="{tx:.1f}" y2="{pad_t + plot_h + 4}" '
                f'stroke="#e2e8f0" stroke-width="1" stroke-dasharray="3,3"/>'
            )
            parts.append(
                f'<text x="{tx:.1f}" y="{pad_t + plot_h + 20}" text-anchor="middle" '
                f'font-family="{MONO}" font-size="10.5" fill="#64748b">{escape(fmt_latency_ms(tick))}</text>'
            )
        parts.append(
            f'<line x1="{x0:.1f}" y1="{pad_t - 4}" x2="{x0:.1f}" y2="{pad_t + plot_h + 4}" '
            f'stroke="#94a3b8" stroke-width="1.2"/>'
        )
        for idx in range(len(categories)):
            gy = pad_t + idx * (group_h + group_gap)
            for e_idx, (key, _, color) in enumerate(ENGINES):
                val = pseries[key][idx]
                by = gy + e_idx * (bar_h + bar_gap)
                bx = x_of(val)
                bw = max(3.0, bx - x0)
                parts.append(
                    f'<rect x="{x0:.1f}" y="{by}" width="{bw:.1f}" height="{bar_h}" rx="2.5" fill="{color}" opacity="0.92"/>'
                )
                parts.append(
                    f'<text x="{x0 + bw + 6:.1f}" y="{by + bar_h - 2.5:.1f}" font-family="{MONO}" '
                    f'font-size="10.5" font-weight="600" fill="#1e293b">{escape(fmt_latency_ms(val))}</text>'
                )

    parts.append(
        f'<text x="{width / 2:.1f}" y="{height - 12}" text-anchor="middle" '
        f'font-family="{FONT}" font-size="11.5" fill="#475569">Median write latency per file — log scale (lower is better)</text>'
    )
    parts.append("</svg>")
    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text("\n".join(parts) + "\n", encoding="utf-8")
