# -*- coding: utf-8 -*-
"""公众号文章《字节粒度 WRR》配图生成脚本（matplotlib，中文用 Hiragino Sans GB）"""
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import FancyBboxPatch, FancyArrowPatch, Rectangle
import os

plt.rcParams["font.sans-serif"] = ["Hiragino Sans GB", "PingFang SC", "Arial Unicode MS"]
plt.rcParams["axes.unicode_minus"] = False

OUT = os.path.dirname(os.path.abspath(__file__))
BLUE, ORANGE, RED, GREEN, GRAY, DARK = "#2F6FB2", "#E8833A", "#C0392B", "#27AE60", "#7F8C8D", "#2C3E50"
LBLUE, LORANGE, LRED, LGREEN, LGRAY = "#DCE9F5", "#FBE3D0", "#F5D9D5", "#D9F0E3", "#ECEFF1"


def box(ax, x, y, w, h, text, fc=LBLUE, ec=BLUE, fs=11, tc=DARK, style="round,pad=0.02", lw=1.5, ls="-"):
    p = FancyBboxPatch((x, y), w, h, boxstyle=style, fc=fc, ec=ec, lw=lw, linestyle=ls, zorder=2)
    ax.add_patch(p)
    ax.text(x + w / 2, y + h / 2, text, ha="center", va="center", fontsize=fs, color=tc, zorder=3, linespacing=1.5)
    return p


def arrow(ax, p1, p2, color=DARK, lw=1.6, style="-|>", ls="-", rad=0.0, ms=14):
    a = FancyArrowPatch(p1, p2, arrowstyle=style, mutation_scale=ms, color=color, lw=lw,
                        linestyle=ls, connectionstyle=f"arc3,rad={rad}", zorder=4)
    ax.add_patch(a)
    return a


def new_ax(w, h, xlim=(0, 12), ylim=(0, 6)):
    fig, ax = plt.subplots(figsize=(w, h))
    ax.set_xlim(*xlim); ax.set_ylim(*ylim); ax.axis("off")
    return fig, ax


def save(fig, name):
    fig.savefig(os.path.join(OUT, name), dpi=150, bbox_inches="tight", facecolor="white")
    plt.close(fig)
    print("saved", name)


def wave(ax, y, levels, x0=0, bw=1.0, color=DARK, lw=2.0, h=0.62):
    """数字波形：levels 为每拍 0/1"""
    xs, ys = [], []
    for i, v in enumerate(levels):
        x = x0 + i * bw
        yy = y + (h if v else 0)
        if xs:
            xs.append(x); ys.append(ys[-1])
        xs.append(x); ys.append(yy)
        xs.append(x + bw); ys.append(yy)
    ax.plot(xs, ys, color=color, lw=lw, solid_capstyle="butt", zorder=3)


# ---------------------------------------------------------------- fig1 背景
def fig1():
    fig = plt.figure(figsize=(12, 4.6))
    ax = fig.add_subplot(1, 2, 1); ax.axis("off"); ax.set_xlim(0, 12); ax.set_ylim(0, 6)
    ax.text(6, 5.6, "等权「包数 RR」的输出时间线（按字节展开）", ha="center", fontsize=12, color=DARK)
    # 交替输出：A 1500B 宽块，B 64B 窄块
    x = 0.4; total = 1500 + 64
    for k in range(3):
        wa = 3.5 * 1500 / total; wb = 3.5 * 64 / total
        box(ax, x, 2.6, wa, 1.1, "A 包\n1500 B", fc=LBLUE, ec=BLUE, fs=11)
        x += wa
        box(ax, x, 2.6, wb, 1.1, "", fc=LORANGE, ec=ORANGE, fs=8)
        ax.text(x + wb / 2, 2.1, "B 64B", ha="center", fontsize=9, color=ORANGE)
        x += wb + 0.06
    ax.annotate("", xy=(11.6, 1.5), xytext=(0.4, 1.5), arrowprops=dict(arrowstyle="-|>", color=GRAY, lw=1.4))
    ax.text(6, 1.05, "时间 →（块宽 = 字节数）", ha="center", fontsize=10, color=GRAY)
    ax.text(6, 4.35, "A、B 各发 1 包，看似公平……", ha="center", fontsize=11, color=DARK)
    ax.text(6, 0.35, "字节份额 A : B ≈ 1500 : 64 ≈ 23 : 1", ha="center", fontsize=12, color=RED, weight="bold")

    ax2 = fig.add_subplot(1, 2, 2)
    import numpy as np
    x = np.arange(2); w = 0.34
    rr = [95.9, 4.1]; bwrr = [50.0, 50.0]
    b1 = ax2.bar(x - w / 2, rr, w, color=ORANGE, label="包数 RR（等权）")
    b2 = ax2.bar(x + w / 2, bwrr, w, color=BLUE, label="字节 WRR（等权）")
    for bars in (b1, b2):
        for r in bars:
            ax2.text(r.get_x() + r.get_width() / 2, r.get_height() + 1.5, f"{r.get_height():.1f}%",
                     ha="center", fontsize=10, color=DARK)
    ax2.set_xticks(x); ax2.set_xticklabels(["端口 A（全 1500B 大包）", "端口 B（全 64B 小包）"], fontsize=10)
    ax2.set_ylabel("输出字节份额", fontsize=11)
    ax2.set_ylim(0, 112); ax2.legend(fontsize=10, loc="upper center")
    ax2.set_title("同样的「等权」，字节份额天差地别", fontsize=12, color=DARK)
    ax2.spines[["top", "right"]].set_visible(False)
    fig.tight_layout()
    save(fig, "fig1_background.png")


# ---------------------------------------------------------------- fig2 架构
def fig2():
    fig, ax = new_ax(12, 6.6, (0, 12), (0, 6.6))
    ax.text(6, 6.3, "StreamByteWrr / StreamFragmentByteWrr 数据通路（每路 ×N，图示一路）", ha="center", fontsize=12.5, color=DARK)
    y = 4.35; h = 0.85
    box(ax, 0.25, y, 1.35, h, "port_in[i]\nStream", fs=10.5)
    box(ax, 2.15, y, 1.75, h, "continueWhen\n(eligible[i])", fc=LGRAY, ec=GRAY, fs=10.5)
    box(ax, 4.45, y, 1.35, h, "S2M pipe\n(可选)", fc="white", ec=GRAY, fs=10.5, ls="--")
    box(ax, 6.35, y, 1.35, h, "M2S pipe\n(可选)", fc="white", ec=GRAY, fs=10.5, ls="--")
    box(ax, 8.25, y - 0.15, 2.0, h + 0.3, "StreamArbiterFactory\nroundRobin\n+ transactionLock\n/ fragmentLock", fc=LBLUE, ec=BLUE, fs=10)
    box(ax, 10.75, y, 1.05, h, "port_out", fs=10.5)
    for x1, x2 in [(1.6, 2.15), (3.9, 4.45), (5.8, 6.35), (7.7, 8.25), (10.25, 10.75)]:
        arrow(ax, (x1, y + h / 2), (x2, y + h / 2))
    ax.text(5.1, 5.5, "Boolean 开关：s2mPipe / m2sPipe（0 或 1 级）", ha="center", fontsize=9.5, color=GRAY)
    # core
    box(ax, 1.3, 0.35, 8.6, 2.5, "", fc="#FBFCFD", ec=BLUE, lw=1.8)
    ax.text(5.6, 2.62, "ByteWrrCore（Area · 协议无关账本，两场景共用）", ha="center", fontsize=11.5, color=BLUE, weight="bold")
    box(ax, 1.6, 0.65, 2.5, 1.55, "寄存器账本\ncredit / has_credit\nround_loaded\n(拍初读 · 同沿写回)", fc=LBLUE, ec=BLUE, fs=9.5)
    box(ax, 4.5, 0.65, 2.4, 1.55, "need_refill\n组合单拍脉冲\n(用原始 valid)", fc=LGRAY, ec=GRAY, fs=9.5)
    box(ax, 7.3, 0.65, 2.3, 1.55, "eligible[i] =\nrefill | ~loaded\n| has_credit", fc=LGREEN, ec=GREEN, fs=9.5)
    arrow(ax, (4.1, 1.42), (4.5, 1.42)); arrow(ax, (6.9, 1.42), (7.3, 1.42))
    # 接口箭头
    arrow(ax, (0.95, y), (0.95, 3.15), color=GRAY)
    ax.text(0.62, 3.5, "valid(原始)", fontsize=9.5, color=GRAY, rotation=90, va="center")
    arrow(ax, (3.0, y), (3.0, 3.15), color=GRAY)
    ax.text(3.12, 3.78, "settle_fire / length", fontsize=8.5, color=GRAY, rotation=90, va="center")
    arrow(ax, (6.9, 3.15), (6.9, y), color=GREEN, lw=2)
    ax.text(7.02, 3.66, "eligible 门控", fontsize=9, color=GREEN, rotation=90, va="center")
    arrow(ax, (11.3, 3.6), (11.3, 2.0), color=GRAY, ls="--")
    ax.text(11.42, 2.9, "credit_cfg[i]\n(软件热更新)", fontsize=9, color=GRAY, va="center")
    ax.plot([11.3, 9.9], [2.0, 2.0], color=GRAY, ls="--", lw=1.4)
    arrow(ax, (10.6, 2.0), (9.9, 2.0), color=GRAY, ls="--")
    ax.text(5.6, 0.08, "结算事件：Stream = fire；Fragment = lastFire（尾拍采样 length）", ha="center", fontsize=10, color=DARK)
    save(fig, "fig2_arch.png")


# ---------------------------------------------------------------- fig3 一轮生命周期
def fig3():
    fig, ax = new_ax(12, 5.1, (0, 12), (0, 5.1))
    ax.text(6, 4.85, "一个租户的「一轮」生命周期（惰性领取：只在结算时充值）", ha="center", fontsize=12.5, color=DARK)
    y = 2.6; h = 1.35
    box(ax, 0.4, y, 3.0, h, "本轮未领取\nloaded=0 · credit≤0\n资格来自 ~loaded", fc=LBLUE, ec=BLUE, fs=10.5)
    box(ax, 4.5, y, 3.0, h, "已领取 · 有余额\nloaded=1 · credit>0\n资格来自 has_credit", fc=LGREEN, ec=GREEN, fs=10.5)
    box(ax, 8.6, y, 3.0, h, "已领取 · 耗尽\nloaded=1 · credit≤0\n本轮出局，等待下一轮", fc=LGRAY, ec=GRAY, fs=10.5)
    arrow(ax, (3.4, y + h / 2), (4.5, y + h / 2), color=BLUE)
    ax.text(3.95, 4.32, "首次结算\ncredit += Q - len", ha="center", fontsize=9.5, color=BLUE)
    arrow(ax, (7.5, y + h / 2), (8.6, y + h / 2), color=GREEN)
    ax.text(8.05, 4.32, "继续结算\ncredit -= len", ha="center", fontsize=9.5, color=GREEN)
    arrow(ax, (10.1, y), (1.9, y), color=ORANGE, rad=-0.3, lw=2)
    ax.text(6, 0.95, "注：首次结算后余额仍 ≤0（大包贴近 Q）→ 直接进入「耗尽」，等下一轮", ha="center", fontsize=9.5, color=GRAY)
    ax.text(6, 0.55, "need_refill 单拍脉冲：所有 valid 通道都已领取且耗尽 → 全员 loaded := 0，开启下一轮", ha="center", fontsize=10.5, color=ORANGE)
    ax.text(6, 0.15, "任意状态 · 空闲(!valid)且非结算拍：credit := min(credit, 0) —— use-it-or-lose-it，防囤积", ha="center", fontsize=10, color=RED)
    save(fig, "fig3_round.png")


# ---------------------------------------------------------------- fig4 反例：无 round_loaded
def fig4():
    fig, ax = new_ax(12, 5.0, (0, 12), (0, 5.0))
    ax.text(6, 4.7, "反例：只用 has_credit 门控（去掉 round_loaded）", ha="center", fontsize=12.5, color=DARK)
    ax.text(6, 4.28, "双通道等权 Q=256B，定长包 64B，两路饱和 —— 每格 1 拍输出", ha="center", fontsize=10.5, color=GRAY)
    seq_bad = list("AAAABBBBAAAABBBB")
    seq_ok = list("ABABABABABABABAB")

    def timeline(y, seq, label, lc):
        ax.text(0.15, y + 0.32, label, fontsize=11, color=lc, weight="bold", va="center")
        for i, s in enumerate(seq):
            x = 2.6 + i * 0.5
            c, fc = (BLUE, LBLUE) if s == "A" else (ORANGE, LORANGE)
            box(ax, x, y, 0.46, 0.62, s, fc=fc, ec=c, fs=11, style="square,pad=0")
        for i in range(16):
            ax.text(2.83 + i * 0.5, y - 0.18, str(i + 1), ha="center", fontsize=7.5, color=GRAY)

    timeline(3.2, seq_bad, "错误版", RED)
    ax.text(10.75, 3.5, "批处理垄断", fontsize=10, color=RED, va="center")
    timeline(1.7, seq_ok, "本方案", GREEN)
    ax.text(10.75, 2.0, "严格交替", fontsize=10, color=GREEN, va="center")
    ax.text(2.6, 0.95, "错误版：A 领到 Q 后 credit>0，B 的 has_credit=0 且 refill=0 → B 被锁在门外，", fontsize=10.5, color=DARK)
    ax.text(2.6, 0.62, "只能等 A 把 256B 花光才轮到 B；若 Q_A=4096、包长 1B，B 要干等 4096 拍。", fontsize=10.5, color=DARK)
    ax.text(2.6, 0.22, "本方案：B 凭 ~loaded 领取本轮配额，之后两路都有 credit → RR 逐拍交替（T3 实测）。", fontsize=10.5, color=GREEN)
    save(fig, "fig4_loaded.png")



# ---------------------------------------------------------------- fig6 反例：Fragment 首拍置位
def fig6():
    fig, ax = new_ax(12, 7.0, (0, 12), (0, 7.0))
    ax.text(6, 6.75, "反例：Fragment 场景 round_loaded 在「首拍 fire」置位（正确应为尾拍 lastFire）", ha="center", fontsize=12, color=DARK)
    x0 = 3.1; bw = 1.45; n = 6
    # 列底色：T0 = refill 事件拍；T1..T3 = 错误版失格窗口
    ax.add_patch(Rectangle((x0, 1.55), bw, 4.75, fc="#FDF3E7", ec="none", zorder=0))
    ax.add_patch(Rectangle((x0 + bw, 1.55), bw * 3, 4.75, fc="#FBEDEA", ec="none", zorder=0))
    for i in range(n):
        ax.text(x0 + i * bw + bw / 2, 6.28, f"T{i}", ha="center", fontsize=10, color=GRAY)
        ax.plot([x0 + i * bw, x0 + i * bw], [1.5, 6.15], color="#E5E8EA", lw=0.8, zorder=1)
    ax.plot([x0 + n * bw, x0 + n * bw], [1.5, 6.15], color="#E5E8EA", lw=0.8, zorder=1)
    rows = [
        ("P0.valid（原始）", [1, 1, 1, 1, 1, 1], DARK, None),
        ("need_refill", [1, 0, 0, 0, 0, 0], ORANGE, None),
        ("loaded[0] 错误版", [1, 1, 1, 1, 1, 1], RED, "首拍 fire 即置 1（credit 未扣）"),
        ("eligible[0] 错误版", [1, 0, 0, 0, 0, 0], RED, None),
        ("gated_valid[0] 错误版", [1, 0, 0, 0, 0, 0], RED, None),
        ("loaded[0] 正确版", [1, 0, 0, 1, 1, 1], GREEN, "refill 沿清 0，尾拍 lastFire 才置 1"),
        ("eligible[0] 正确版", [1, 1, 1, 1, 1, 1], GREEN, "~loaded 接管资格 → 整包连续传完"),
    ]
    ys = [5.55, 4.85, 4.15, 3.45, 2.75, 1.85, 1.15]
    for (label, lv, c, note), y in zip(rows, ys):
        ax.text(x0 - 0.15, y + 0.3, label, ha="right", va="center", fontsize=10, color=c)
        wave(ax, y, lv, x0=x0, bw=bw, color=c)
        if note:
            ax.text(x0 + n * bw + 0.1, y + 0.3, note, fontsize=8.2, color=c, va="center")
    # 分片标注
    for i, t in enumerate(["first", "mid", "last", "…", "", ""]):
        if t:
            ax.text(x0 + i * bw + bw / 2, 6.02, t, ha="center", fontsize=8.5, color=BLUE)
    # 事件标注（列底色 + 底部说明，不穿越波形）
    ax.text(6, 1.05, "T0：refill 脉冲，P0 首拍 fire（错误版在此置 loaded=1，credit 未扣）",
            ha="center", fontsize=9, color=ORANGE)
    ax.text(6, 0.55, "T1 起：loaded=1 & credit≤0 & refill=0 → eligible=0\nfragmentLock 已锁定 P0，包中途撤 valid → 整包永远传不完（死锁）",
            ha="center", fontsize=9, color=RED, linespacing=1.5)
    ax.plot([x0 + bw, x0 + bw], [1.55, 6.15], color=RED, lw=1.2, ls=":", zorder=1)
    save(fig, "fig6_frag.png")


# ---------------------------------------------------------------- fig7 反例：先置位后判断
def fig7():
    fig, ax = new_ax(12, 5.6, (0, 12), (0, 5.6))
    ax.text(6, 5.3, "反例：「先置位 round_loaded，再用新值判断是否加 Q」（同沿竞争）", ha="center", fontsize=12.5, color=DARK)
    box(ax, 0.6, 4.35, 10.8, 0.62, "拍初快照：need_refill=0 · loaded_B=0 · credit_B=0 · Q=256 ｜ 事件：B 本拍 fire，len=64",
        fc=LGRAY, ec=GRAY, fs=10.5, style="square,pad=0.02")
    # 左：正确
    box(ax, 0.6, 3.35, 5.1, 0.62, "正确：全部读拍初值，同沿写回", fc=LGREEN, ec=GREEN, fs=11, style="square,pad=0.02")
    steps_l = ["take_quota = refill(0) || !loaded(拍初=0) = 1",
               "credit = 0 + 256 - 64 = 192",
               "has_credit := 1，loaded := 1（同一时钟沿）"]
    for i, s in enumerate(steps_l):
        box(ax, 0.85, 2.55 - i * 0.72, 4.6, 0.58, s, fc="white", ec=GREEN, fs=9.5, style="square,pad=0.02")
        if i < 2:
            arrow(ax, (3.15, 2.55 - i * 0.72), (3.15, 2.55 - i * 0.72 - 0.14), color=GREEN, ms=10)
    box(ax, 0.85, 0.25, 4.6, 0.62, "B 本轮继续参与调度 √", fc=LGREEN, ec=GREEN, fs=11, style="square,pad=0.02")
    # 右：错误
    box(ax, 6.3, 3.35, 5.1, 0.62, "错误：先置位，再判断", fc=LRED, ec=RED, fs=11, style="square,pad=0.02")
    steps_r = ["loaded_B := 1（先写标志）",
               "take_quota = refill(0) || !loaded(新值=1) = 0",
               "credit = 0 - 64 = -64（Q 没有加上！）"]
    for i, s in enumerate(steps_r):
        box(ax, 6.55, 2.55 - i * 0.72, 4.6, 0.58, s, fc="white", ec=RED, fs=9.5, style="square,pad=0.02")
        if i < 2:
            arrow(ax, (8.85, 2.55 - i * 0.72), (8.85, 2.55 - i * 0.72 - 0.14), color=RED, ms=10)
    box(ax, 6.55, 0.25, 4.6, 0.62, "has_credit=0 & loaded=1 → B 本轮失格 ×", fc=LRED, ec=RED, fs=10.5, style="square,pad=0.02")
    ax.text(6, 0.02, "后果：256B 配额凭空蒸发，加权比例失真；负债逐轮累积，极端时退化为每轮 1 包", ha="center", fontsize=10, color=RED)
    save(fig, "fig7_race.png")



# ---------------------------------------------------------------- fig9 仿真实测
def fig9():
    import numpy as np
    fig, axes = plt.subplots(1, 2, figsize=(12, 4.6))
    ax = axes[0]
    x = np.arange(4); w = 0.36
    tgt = [50, 25, 12.5, 12.5]; meas = [49.92, 25.00, 12.54, 12.54]
    b1 = ax.bar(x - w / 2, tgt, w, color=LGRAY, edgecolor=GRAY, label="目标（Q 比例）")
    b2 = ax.bar(x + w / 2, meas, w, color=BLUE, label="实测字节份额")
    for bars in (b1, b2):
        for r in bars:
            ax.text(r.get_x() + r.get_width() / 2, r.get_height() + 0.8, f"{r.get_height():.2f}", ha="center", fontsize=8.5, color=DARK)
    ax.set_xticks(x); ax.set_xticklabels(["port0\nQ=1024", "port1\nQ=512", "port2\nQ=256", "port3\nQ=256"], fontsize=9.5)
    ax.set_ylabel("字节份额 %"); ax.set_ylim(0, 60)
    ax.set_title("T4：4 通道加权公平（L=64B，满压力稳态窗口）", fontsize=11.5, color=DARK)
    ax.legend(fontsize=9); ax.spines[["top", "right"]].set_visible(False)

    ax = axes[1]
    x = np.arange(2)
    tgt = [66.67, 33.33]; meas = [66.81, 33.19]
    b1 = ax.bar(x - w / 2, tgt, w, color=LGRAY, edgecolor=GRAY, label="目标（Q=512:256）")
    b2 = ax.bar(x + w / 2, meas, w, color=ORANGE, label="实测字节份额")
    for bars in (b1, b2):
        for r in bars:
            ax.text(r.get_x() + r.get_width() / 2, r.get_height() + 0.8, f"{r.get_height():.2f}", ha="center", fontsize=9, color=DARK)
    ax.set_xticks(x); ax.set_xticklabels(["port0：全 256B 最大包", "port1：全 1B 最小包"], fontsize=9.5)
    ax.set_ylabel("字节份额 %"); ax.set_ylim(0, 80)
    ax.set_title("T14：2:1 配比，最大/最小包长极端混合", fontsize=11.5, color=DARK)
    ax.legend(fontsize=9); ax.spines[["top", "right"]].set_visible(False)
    fig.tight_layout()
    save(fig, "fig9_sim.png")


# ---------------------------------------------------------------- fig10 meter 与 WRR 分工
def fig10():
    fig, ax = new_ax(12, 7.4, (0, 12), (0, 7.4))
    ax.text(6, 7.15, "已有 meter，为什么还要 byte WRR？（10G 链路、租户 A 桶深 CBS=1MB 示例）", ha="center", fontsize=12.5, color=DARK)
    ax.text(6, 6.7, "meter 桶深常配到 MB 级（容纳 TCP 突发、避免误丢合规包）；满桶可按线速瞬时释放，且完全「合规」", ha="center", fontsize=10, color=GRAY)
    h = 0.7
    # 行 1：FIFO，突发入队快于排空
    y = 5.55
    ax.text(0.15, y + h / 2, "meter + FIFO\n(突发入队快于排空)", fontsize=10, color=RED, va="center", weight="bold")
    box(ax, 3.2, y, 6.0, h, "A 的合规突发 1MB ≈ 800μs 线速垄断", fc=LBLUE, ec=BLUE, fs=10.5)
    for k in range(3):
        box(ax, 9.35 + k * 0.45, y, 0.38, h, "B", fc=LORANGE, ec=ORANGE, fs=9, style="square,pad=0")
    ax.text(10.85, y + h / 2, "B 排在突发后\n等待可达 800μs", fontsize=9.5, color=RED, va="center")
    ax.text(3.2, y - 0.3, "整波突发先入队（入口快于出口/多突发叠加）：B 只能排在 1MB 积压之后", fontsize=9.5, color=RED)
    # 行 2：包数 RR，逐包交替但字节份额被挤压
    y2 = 3.95
    ax.text(0.15, y2 + h / 2, "meter +\n包数 RR", fontsize=10, color=RED, va="center", weight="bold")
    x = 3.2
    for k in range(4):
        box(ax, x, y2, 1.45, h, "A 1500B", fc=LBLUE, ec=BLUE, fs=9.5, style="square,pad=0"); x += 1.5
        box(ax, x, y2, 0.14, h, "", fc=LORANGE, ec=ORANGE, fs=8, style="square,pad=0"); x += 0.2
    ax.text(10.85, y2 + h / 2, "B 份额 ≈ 4%\n积压贯穿突发", fontsize=9.5, color=RED, va="center")
    ax.text(3.2, y2 - 0.3, "B 确实逐包插队（窄块=B 64B），但字节份额仅 64:1500 ≈ 4%；需求高于份额则越积越多", fontsize=9.5, color=RED)
    # 行 3：byte WRR，份额与等待同时被隔离
    y3 = 2.35
    ax.text(0.15, y3 + h / 2, "meter +\nbyte WRR", fontsize=10, color=GREEN, va="center", weight="bold")
    x = 3.2
    for k in range(6):
        box(ax, x, y3, 0.85, h, "A", fc=LBLUE, ec=BLUE, fs=9.5, style="square,pad=0"); x += 0.9
        box(ax, x, y3, 0.3, h, "B", fc=LORANGE, ec=ORANGE, fs=9, style="square,pad=0"); x += 0.35
    ax.text(10.85, y3 + h / 2, "B 每轮领 Q_B\n份额不被挤压", fontsize=9.5, color=GREEN, va="center")
    ax.text(3.2, y3 - 0.3, "B 的份额按字节配额保障；A 的连续垄断封顶一轮，与 meter 桶深无关", fontsize=9.5, color=GREEN)
    ax.text(6, 1.0, "分工：meter = 每租户准入 policing（长期速率 + 突发额度）；byte WRR = 共享链路上租户间的瞬时隔离", ha="center", fontsize=10.5, color=DARK)
    ax.text(6, 0.55, "这也解释了 min(credit, 0) 钳位：调度器自己不能变成第二个「深桶」", ha="center", fontsize=9.5, color=GRAY)
    save(fig, "fig10_meter.png")


if __name__ == "__main__":
    fig1(); fig2(); fig3(); fig4(); fig6(); fig7(); fig9(); fig10()
    print("all figures done ->", OUT)