
#############################
from pathlib import Path

import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
from matplotlib.lines import Line2D
from matplotlib.patches import Patch

# ==================== 1.  ====================
history_dir = Path('Modified code/organized_results')
forecast_dir = Path('Forecast_2026')
save_dir = forecast_dir / 'plots'
save_dir.mkdir(parents=True, exist_ok=True)

seeds = [3, 7, 11, 13, 15]
graphs = ['Dynamic', 'Adaptive']  
splits = ['train', 'validate', 'test', 'forecast']
states = [
    'AC', 'AL', 'AM', 'AP', 'BA', 'CE', 'DF', 'ES', 'GO',
    'MA', 'MG', 'MS', 'MT', 'PA', 'PB', 'PE', 'PI', 'PR',
    'RJ', 'RN', 'RO', 'RR', 'RS', 'SC', 'SE', 'SP', 'TO'
]
colors = {
    'train': 'tab:blue', 'validate': 'tab:orange',
    'test': 'tab:green', 'forecast': 'tab:purple'
}

STATE_SIZE = 16
AXIS_LABEL_SIZE = 16
TICK_SIZE = 9
MODE_SIZE = 10
LEGEND_SIZE = 15
DPI = 250

plt.rcParams['font.family'] = ['Times New Roman', 'DejaVu Serif']
plt.rcParams['axes.unicode_minus'] = False
plt.rcParams['pdf.fonttype'] = 42

true_cases = np.load(history_dir / 'true_cases.npy')

# ==================== 2.  ====================
for feature in [2, 4]:
    results = {}

    for graph in graphs:
        mode = f'{graph.lower()}_f{feature}'

        frame = pd.read_csv(history_dir / mode / 'baseline.csv')
        frame = frame[frame['split'].isin(splits[:3])].copy()

        frame = frame.sort_values([
            'split', 'target_month_index', 'state', 'step', 'origin_index'
        ]).drop_duplicates(
            ['split', 'target_month_index', 'state'], keep='first'
        )

        predictions = np.stack([
            np.load(forecast_dir / mode / f'seed{seed}' / 'cases_2026.npy')
            for seed in seeds
        ])
        mean = predictions.mean(axis=0)
        std = predictions.std(axis=0, ddof=1)

        future = pd.DataFrame({
            'split': 'forecast',
            'target_month_index': np.repeat(np.arange(72, 84), 27),
            'state': np.tile(states, 12),
            'step': np.repeat([1] * 10 + [2, 3], 27),
            'mean': mean.reshape(-1),
            'std': std.reshape(-1)
        })
        results[graph] = pd.concat([frame, future], ignore_index=True)

    # ==================== 3.  ====================
    for view in ['history_and_2026', '2026_only']:
        show_history = view == 'history_and_2026'

        if show_history:
            plot_splits = splits
            month_ticks = [1, 13, 25, 37, 49, 61, 73]
            month_labels = ['2020', '2021', '2022', '2023',
                            '2024', '2025', '2026']
            x_limits = (0.5, 84.5)
            legend_items = [
                Line2D([0], [0], color='black', lw=1.8, label='Ground truth'),
                Line2D([0], [0], color=colors['train'], lw=1.8, label='Train'),
                Line2D([0], [0], color=colors['validate'], lw=1.8, label='Validate'),
                Line2D([0], [0], color=colors['test'], lw=1.8, label='Test')
            ]
        else:
            plot_splits = ['forecast']
            month_ticks = np.arange(73, 85)
            month_labels = [f'{m:02d}' for m in range(1, 13)]
            x_limits = (72.5, 84.5)
            legend_items = []

        legend_items += [
            Line2D([0], [0], color=colors['forecast'], lw=1.8,
                   label='Forecast'),
            Patch(facecolor='#888888', alpha=0.20, label='Mean ± SD'),
            Line2D([0], [0], color='#666666', marker='^', ls='None',
                   markersize=7, label='Step 2'),
            Line2D([0], [0], color='#666666', marker='s', ls='None',
                   markersize=7, label='Step 3')
        ]

        fig = plt.figure(figsize=(24, 29))
        fig.legend(
            handles=legend_items, loc='upper center',
            bbox_to_anchor=(0.5, 0.972), ncol=4,
            fontsize=LEGEND_SIZE, frameon=False, columnspacing=2.0
        )
        outer = fig.add_gridspec(
            7, 4, left=0.065, right=0.985, bottom=0.055, top=0.930,
            wspace=0.22, hspace=0.17
        )

        # ==================== 4.  ====================
        for panel_idx, state in enumerate(states):
            row, col = divmod(panel_idx, 4)
            inner = outer[row, col].subgridspec(2, 1, hspace=0.06)
            ax_top = fig.add_subplot(inner[0])
            ax_bottom = fig.add_subplot(inner[1], sharex=ax_top)
            axes = [ax_top, ax_bottom]

            for ax, graph in zip(axes, graphs):
                for start, end, split in [
                    (0.5, 48.5, 'train'), (48.5, 60.5, 'validate'),
                    (60.5, 72.5, 'test'), (72.5, 84.5, 'forecast')
                ]:
                    if split in plot_splits:
                        ax.axvspan(start, end, color=colors[split], alpha=0.10)

                previous_point = None

                for split in plot_splits:
                    d = results[graph]
                    d = d[(d['state'] == state) & (d['split'] == split)]
                    d = d.sort_values('target_month_index')

                    x = d['target_month_index'].to_numpy() + 1
                    y = d['mean'].to_numpy()
                    sd = d['std'].to_numpy()
                    steps = d['step'].to_numpy()
                    color = colors[split]

                    if previous_point is not None and x[0] == previous_point[0] + 1:
                        px, py, psd = previous_point
                        ax.plot([px, x[0]], [py, y[0]], color=color, lw=1.3)
                        ax.fill_between(
                            [px, x[0]], np.maximum([py - psd, y[0] - sd[0]], 0),
                            [py + psd, y[0] + sd[0]], color=color,
                            alpha=0.10, linewidth=0
                        )

                    breaks = np.where(np.diff(x) > 1)[0] + 1
                    for part in np.split(np.arange(len(x)), breaks):
                        ax.plot(x[part], y[part], color=color, lw=1.3)
                        ax.fill_between(
                            x[part], np.maximum(y[part] - sd[part], 0),
                            y[part] + sd[part], color=color, alpha=0.10, linewidth=0
                        )

                    for step, marker in [(2, '^'), (3, 's')]:
                        use = steps == step
                        ax.scatter(x[use], y[use], color=color, marker=marker,
                                   s=15, zorder=4)

                    previous_point = (x[-1], y[-1], sd[-1])

                if show_history:
                    ax.plot(
                        np.arange(1, 73), true_cases[:, panel_idx],
                        color='black', lw=1.5, marker='o', markersize=1.7, zorder=5
                    )

                ax.text(
                    0.98, 0.92, graph, transform=ax.transAxes,
                    ha='right', va='top', fontsize=MODE_SIZE, fontweight='bold'
                )
                ax.set_xlim(*x_limits)
                ax.tick_params(axis='both', labelsize=TICK_SIZE)
                ax.grid(axis='y', alpha=0.18)
                if col == 0:
                    ax.set_ylabel('Cases', fontsize=AXIS_LABEL_SIZE)

            upper = max(ax.get_ylim()[1] for ax in axes)
            for ax in axes:
                ax.set_ylim(0, max(upper, 1))

            ax_top.set_title(state, fontsize=STATE_SIZE, fontweight='bold', pad=5)
            ax_top.tick_params(axis='x', labelbottom=False)
            ax_bottom.set_xticks(month_ticks)
            ax_bottom.set_xticklabels(month_labels, fontsize=TICK_SIZE)

            last_row = (len(states) - 1 - col) // 4
            if row == last_row:
                ax_bottom.set_xlabel(
                    'Month' if show_history else 'Month (2026)',
                    fontsize=AXIS_LABEL_SIZE
                )

        # ==================== 5.  ====================
        for extension in ['png', 'pdf']:
            path = save_dir / f'f{feature}_{view}_27_states_4x7.{extension}'
            fig.savefig(path, dpi=DPI, bbox_inches='tight')
            plt.close(fig)



#############################


from pathlib import Path

import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
from matplotlib.lines import Line2D
from matplotlib.patches import Patch

# ==================== 1.  ====================
history_dir = Path('Modified code/organized_results')
forecast_dir = Path('Forecast_2026')
save_dir = forecast_dir / 'plots_beta'
save_dir.mkdir(parents=True, exist_ok=True)

graphs = ['Dynamic', 'Adaptive']  
splits = ['train', 'validate', 'test', 'forecast']
states = [
    'AC', 'AL', 'AM', 'AP', 'BA', 'CE', 'DF', 'ES', 'GO',
    'MA', 'MG', 'MS', 'MT', 'PA', 'PB', 'PE', 'PI', 'PR',
    'RJ', 'RN', 'RO', 'RR', 'RS', 'SC', 'SE', 'SP', 'TO'
]
colors = {
    'train': 'tab:blue', 'validate': 'tab:orange',
    'test': 'tab:green', 'forecast': 'tab:purple'
}

STATE_SIZE = 16
AXIS_LABEL_SIZE = 16
TICK_SIZE = 9
MODE_SIZE = 10
LEGEND_SIZE = 15
DPI = 250

plt.rcParams['font.family'] = ['Times New Roman', 'DejaVu Serif']
plt.rcParams['axes.unicode_minus'] = False
plt.rcParams['mathtext.fontset'] = 'stix'
plt.rcParams['pdf.fonttype'] = 42

# ==================== 2.  ====================
for feature in [2, 4]:
    results = {}

    for graph in graphs:
        mode = f'{graph.lower()}_f{feature}'

        frame = pd.read_csv(history_dir / mode / 'baseline_beta.csv')
        if 'kind' in frame.columns:
            frame = frame[frame['kind'] == 'effective'].copy()
        frame = frame[frame['split'].isin(splits[:3])].copy()

        frame = frame.sort_values([
            'split', 'target_month_index', 'state', 'step', 'origin_index'
        ]).drop_duplicates(
            ['split', 'target_month_index', 'state'], keep='first'
        )

        summary_dir = forecast_dir / mode / 'seed_summary'
        mean = np.load(summary_dir / 'beta_2026_mean.npy')
        beta_seeds = np.load(summary_dir / 'beta_2026_by_seed.npy')
        std = beta_seeds.std(axis=0, ddof=1)

        future = pd.DataFrame({
            'split': 'forecast',
            'target_month_index': np.repeat(np.arange(72, 84), 27),
            'state': np.tile(states, 12),
            'step': np.repeat([1] * 10 + [2, 3], 27),
            'mean': mean.reshape(-1),
            'std': std.reshape(-1)
        })
        results[graph] = pd.concat([frame, future], ignore_index=True)

    # ==================== 3.  ====================
    for view in ['history_and_2026', '2026_only']:
        show_history = view == 'history_and_2026'

        if show_history:
            plot_splits = splits
            month_ticks = [1, 13, 25, 37, 49, 61, 73]
            month_labels = ['2020', '2021', '2022', '2023',
                            '2024', '2025', '2026']
            x_limits = (0.5, 84.5)
            legend_items = [
                Line2D([0], [0], color=colors['train'], lw=1.8, label='Train'),
                Line2D([0], [0], color=colors['validate'], lw=1.8, label='Validate'),
                Line2D([0], [0], color=colors['test'], lw=1.8, label='Test')
            ]
        else:
            plot_splits = ['forecast']
            month_ticks = np.arange(73, 85)
            month_labels = [f'{m:02d}' for m in range(1, 13)]
            x_limits = (72.5, 84.5)
            legend_items = []

        legend_items += [
            Line2D([0], [0], color=colors['forecast'], lw=1.8,
                   label='Forecast'),
            Patch(facecolor='#888888', alpha=0.20, label='Mean ± SD'),
            Line2D([0], [0], color='#666666', marker='^', ls='None',
                   markersize=7, label='Step 2'),
            Line2D([0], [0], color='#666666', marker='s', ls='None',
                   markersize=7, label='Step 3')
        ]

        fig = plt.figure(figsize=(24, 29))
        fig.legend(
            handles=legend_items, loc='upper center',
            bbox_to_anchor=(0.5, 0.972), ncol=4,
            fontsize=LEGEND_SIZE, frameon=False, columnspacing=2.0
        )
        outer = fig.add_gridspec(
            7, 4, left=0.065, right=0.985, bottom=0.055, top=0.930,
            wspace=0.22, hspace=0.17
        )

        # ==================== 4.  ====================
        for panel_idx, state in enumerate(states):
            row, col = divmod(panel_idx, 4)
            inner = outer[row, col].subgridspec(2, 1, hspace=0.06)
            ax_top = fig.add_subplot(inner[0])
            ax_bottom = fig.add_subplot(inner[1], sharex=ax_top)
            axes = [ax_top, ax_bottom]

            for ax, graph in zip(axes, graphs):
                for start, end, split in [
                    (0.5, 48.5, 'train'), (48.5, 60.5, 'validate'),
                    (60.5, 72.5, 'test'), (72.5, 84.5, 'forecast')
                ]:
                    if split in plot_splits:
                        ax.axvspan(start, end, color=colors[split], alpha=0.10)

                previous_point = None

                for split in plot_splits:
                    d = results[graph]
                    d = d[(d['state'] == state) & (d['split'] == split)]
                    d = d.sort_values('target_month_index')

                    x = d['target_month_index'].to_numpy() + 1
                    y = d['mean'].to_numpy()
                    sd = d['std'].to_numpy()
                    steps = d['step'].to_numpy()
                    color = colors[split]

                    if previous_point is not None and x[0] == previous_point[0] + 1:
                        px, py, psd = previous_point
                        ax.plot([px, x[0]], [py, y[0]], color=color, lw=1.3)
                        ax.fill_between(
                            [px, x[0]], np.maximum([py - psd, y[0] - sd[0]], 0),
                            [py + psd, y[0] + sd[0]], color=color,
                            alpha=0.10, linewidth=0
                        )

                    breaks = np.where(np.diff(x) > 1)[0] + 1
                    for part in np.split(np.arange(len(x)), breaks):
                        ax.plot(x[part], y[part], color=color, lw=1.3)
                        ax.fill_between(
                            x[part], np.maximum(y[part] - sd[part], 0),
                            y[part] + sd[part], color=color, alpha=0.10, linewidth=0
                        )

                    for step, marker in [(2, '^'), (3, 's')]:
                        use = steps == step
                        ax.scatter(x[use], y[use], color=color, marker=marker,
                                   s=15, zorder=4)

                    previous_point = (x[-1], y[-1], sd[-1])

                ax.text(
                    0.98, 0.92, graph, transform=ax.transAxes,
                    ha='right', va='top', fontsize=MODE_SIZE, fontweight='bold'
                )
                ax.set_xlim(*x_limits)
                ax.tick_params(axis='both', labelsize=TICK_SIZE)
                ax.grid(axis='y', alpha=0.18)
                if col == 0:
                    ax.set_ylabel(r'$\beta(t)$', fontsize=AXIS_LABEL_SIZE, labelpad=10)

            y_min = min(ax.get_ylim()[0] for ax in axes)
            y_max = max(ax.get_ylim()[1] for ax in axes)
            y_pad = 0.05 * (y_max - y_min) if y_max > y_min else 0.1
            for ax in axes:
                ax.set_ylim(max(0, y_min - y_pad), y_max + y_pad)

            ax_top.set_title(state, fontsize=STATE_SIZE, fontweight='bold', pad=5)
            ax_top.tick_params(axis='x', labelbottom=False)
            ax_bottom.set_xticks(month_ticks)
            ax_bottom.set_xticklabels(month_labels, fontsize=TICK_SIZE)

            last_row = (len(states) - 1 - col) // 4
            if row == last_row:
                ax_bottom.set_xlabel(
                    'Month' if show_history else 'Month (2026)',
                    fontsize=AXIS_LABEL_SIZE
                )

        # ==================== 5.  ====================
        for extension in ['png', 'pdf']:
            path = save_dir / f'f{feature}_beta_{view}_27_states_4x7.{extension}'
            fig.savefig(path, dpi=DPI, bbox_inches='tight')
            plt.close(fig)


