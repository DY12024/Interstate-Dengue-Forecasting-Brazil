from pathlib import Path

import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
from matplotlib.lines import Line2D
from matplotlib.patches import Patch


# ==================== 1.  ====================
data_dir = Path('organized_results')

save_dir = data_dir / 'plots'

graphs = ['Dynamic', 'Adaptive']  # 
modes = ['train', 'validate', 'test']

states = [
    'AC', 'AL', 'AM', 'AP', 'BA', 'CE', 'DF', 'ES', 'GO',
    'MA', 'MG', 'MS', 'MT', 'PA', 'PB', 'PE', 'PI', 'PR',
    'RJ', 'RN', 'RO', 'RR', 'RS', 'SC', 'SE', 'SP', 'TO'
]

colors = {
    'train': 'tab:blue',
    'validate': 'tab:orange',
    'test': 'tab:green'
}

styles = {
    'baseline': '-',
    'node_input': '--',
    'multiplier': ':'
}

labels = {
    'baseline': 'Without suitability',
    'node_input': 'Suitability as node input',
    'multiplier': 'Suitability multiplier'
}

month_ticks = [1, 13, 25, 37, 49, 61]
month_labels = ['2020', '2021', '2022', '2023', '2024', '2025']

#
STATE_SIZE = 16
AXIS_LABEL_SIZE = 16
TICK_SIZE = 9
MODE_SIZE = 10
LEGEND_SIZE = 15

plt.rcParams['font.family'] = ['Times New Roman', 'DejaVu Serif']
plt.rcParams['axes.unicode_minus'] = False
plt.rcParams['pdf.fonttype'] = 42


# ==================== 2.  ====================
true_cases = np.load(
    data_dir / 'true_cases.npy',
    allow_pickle=False
)

if true_cases.shape != (72, 27):
    raise ValueError(
        'true_cases.npy应为(72个月,27州)，州顺序与states一致'
    )

results = {}

for graph in graphs:
    results[graph] = {}

    for method in styles:
        file = (
            data_dir
            / f'{graph.lower()}_f4'
            / f'{method}.csv'
        )

        frame = pd.read_csv(file)

        required = {
            'split', 'origin_index', 'target_month_index',
            'step', 'state', 'mean', 'std'
        }

        if not required.issubset(frame.columns):
            raise ValueError(
                f'{file}: 请读取预测CSV，不是summary或metrics文件'
            )

        if not frame['step'].isin([1, 2, 3]).all():
            raise ValueError(f'{file}: step必须为1、2、3')

        if (
            not np.isfinite(frame[['mean', 'std']].to_numpy()).all()
            or (frame['std'] < 0).any()
        ):
            raise ValueError(f'{file}: mean/std无效')

             frame = frame.sort_values([
            'split', 'target_month_index',
            'state', 'step', 'origin_index'
        ])

        frame = frame.drop_duplicates(
            ['split', 'target_month_index', 'state'],
            keep='first'
        )

        results[graph][method] = frame


# ==================== 3.  ====================
legend_items = [
    Line2D(
        [0], [0], color='black', lw=1.8,
        label='Ground truth'
    ),
    Line2D(
        [0], [0], color=colors['train'], lw=1.8,
        label='Train'
    ),
    Line2D(
        [0], [0], color=colors['validate'], lw=1.8,
        label='Validate'
    ),
    Line2D(
        [0], [0], color=colors['test'], lw=1.8,
        label='Test'
    ),
    *[
        Line2D(
            [0], [0], color='#666666',
            ls=style, lw=1.8,
            label=labels[method]
        )
        for method, style in styles.items()
    ],
    Patch(
        facecolor='#888888',
        alpha=0.20,
        label='Mean ± SD'
    ),
    Line2D(
        [0], [0], color='#666666',
        marker='^', ls='None', markersize=7,
        label='Step 2'
    ),
    Line2D(
        [0], [0], color='#666666',
        marker='s', ls='None', markersize=7,
        label='Step 3'
    )
]

fig = plt.figure(figsize=(24, 29))

fig.legend(
    handles=legend_items,
    loc='upper center',
    bbox_to_anchor=(0.5, 0.972),
    ncol=5,
    fontsize=LEGEND_SIZE,
    frameon=False,
    columnspacing=2.2
)

# 
outer = fig.add_gridspec(
    7, 4,
    left=0.065,
    right=0.985,
    bottom=0.055,
    top=0.930,
    wspace=0.22,
    hspace=0.17
)

last_row_in_column = {
    col: max(
        i // 4
        for i in range(len(states))
        if i % 4 == col
    )
    for col in range(4)
}


# ==================== 4.  ====================
for panel_idx, state in enumerate(states):
    row, col = divmod(panel_idx, 4)

    inner = outer[row, col].subgridspec(
        2, 1,
        hspace=0.06
    )

    ax_top = fig.add_subplot(inner[0])
    ax_bottom = fig.add_subplot(inner[1], sharex=ax_top)
    axes = [ax_top, ax_bottom]

    for ax, graph in zip(axes, graphs):

        # 
        for start, end, mode in [
            (0.5, 48.5, 'train'),
            (48.5, 60.5, 'validate'),
            (60.5, 72.5, 'test')
        ]:
            ax.axvspan(
                start, end,
                color=colors[mode],
                alpha=0.10
            )

        for method, style in styles.items():
            previous_point = None

            for mode in modes:
                frame = results[graph][method]

                d = frame[
                    (frame['state'] == state)
                    & (frame['split'] == mode)
                ].sort_values('target_month_index')

                if d.empty:
                    raise ValueError(
                        f'{graph}/{method}/{mode}/{state}: 没有预测数据'
                    )

                # 
                months = d['target_month_index'].to_numpy() + 1
                mean = d['mean'].to_numpy()
                std = d['std'].to_numpy()
                steps = d['step'].to_numpy()

                # 
                if (
                    previous_point is not None
                    and months[0] == previous_point[0] + 1
                ):
                    pm, pv, ps = previous_point

                    ax.plot(
                        [pm, months[0]],
                        [pv, mean[0]],
                        color=colors[mode],
                        ls=style,
                        lw=1.3
                    )

                    ax.fill_between(
                        [pm, months[0]],
                        [pv - ps, mean[0] - std[0]],
                        [pv + ps, mean[0] + std[0]],
                        color=colors[mode],
                        alpha=0.10,
                        linewidth=0
                    )

                # 
                breaks = np.where(np.diff(months) > 1)[0] + 1
                parts = np.split(np.arange(len(months)), breaks)

                for part in parts:
                    ax.plot(
                        months[part],
                        mean[part],
                        color=colors[mode],
                        ls=style,
                        lw=1.3
                    )

                    ax.fill_between(
                        months[part],
                        mean[part] - std[part],
                        mean[part] + std[part],
                        color=colors[mode],
                        alpha=0.10,
                        linewidth=0
                    )

                # 
                for step, marker in [(2, '^'), (3, 's')]:
                    use = steps == step

                    if np.any(use):
                        ax.scatter(
                            months[use],
                            mean[use],
                            color=colors[mode],
                            marker=marker,
                            s=15,
                            zorder=4
                        )

                previous_point = (
                    months[-1],
                    mean[-1],
                    std[-1]
                )

        # 
        ax.plot(
            np.arange(1, 73),
            true_cases[:, panel_idx],
            color='black',
            lw=1.5,
            marker='o',
            markersize=1.7,
            zorder=5
        )

        ax.text(
            0.98, 0.92,
            graph,
            transform=ax.transAxes,
            ha='right',
            va='top',
            fontsize=MODE_SIZE,
            fontweight='bold'
        )

        ax.set_xlim(0.5, 72.5)
        ax.tick_params(axis='both', labelsize=TICK_SIZE)
        ax.grid(axis='y', alpha=0.18)

        if col == 0:
            ax.set_ylabel('Cases', fontsize=AXIS_LABEL_SIZE)

    # 
    upper = max(ax.get_ylim()[1] for ax in axes)

    for ax in axes:
        ax.set_ylim(0, max(upper, 1))

    ax_top.set_title(
        state,
        fontsize=STATE_SIZE,
        fontweight='bold',
        pad=5
    )

    ax_top.tick_params(axis='x', labelbottom=False)

    ax_bottom.set_xticks(month_ticks)
    ax_bottom.set_xticklabels(
        month_labels,
        fontsize=TICK_SIZE
    )

    if row == last_row_in_column[col]:
        ax_bottom.set_xlabel(
            'Month',
            fontsize=AXIS_LABEL_SIZE
        )


# ==================== 5.  ====================
save_dir.mkdir(parents=True, exist_ok=True)

for extension in ['pdf', 'png']:
    path = save_dir / f'f4_27_states_4x7.{extension}'

    fig.savefig(
        path,
        dpi=250,
        bbox_inches='tight'
    )

    print('已保存：', path)

plt.close(fig)




############################################################################################
from pathlib import Path
import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
from matplotlib.lines import Line2D
from matplotlib.patches import Patch

# ==================== 1.  ====================
data_dir = Path('organized_results')
FEATURES = 2  # 
save_dir = data_dir / 'plots'
graphs = ['Dynamic', 'Adaptive']
modes = ['train', 'validate', 'test']
states = [
    'AC', 'AL', 'AM', 'AP', 'BA', 'CE', 'DF', 'ES', 'GO',
    'MA', 'MG', 'MS', 'MT', 'PA', 'PB', 'PE', 'PI', 'PR',
    'RJ', 'RN', 'RO', 'RR', 'RS', 'SC', 'SE', 'SP', 'TO'
]
colors = {'train': 'tab:blue', 'validate': 'tab:orange', 'test': 'tab:green'}
styles = {'baseline': '-', 'node_input': '--', 'multiplier': ':'}
labels = {'baseline': 'Without suitability', 'node_input': 'Suitability as node input',
          'multiplier': 'Suitability multiplier'}
month_ticks = [1, 13, 25, 37, 49, 61]
month_labels = ['2020', '2021', '2022', '2023', '2024', '2025']
# 
STATE_SIZE = 16
AXIS_LABEL_SIZE = 16
TICK_SIZE = 9
MODE_SIZE = 10
LEGEND_SIZE = 15
plt.rcParams['font.family'] = ['Times New Roman', 'DejaVu Serif']
plt.rcParams['axes.unicode_minus'] = False
plt.rcParams['mathtext.fontset'] = 'stix'
plt.rcParams['pdf.fonttype'] = 42

# ==================== 2.  ====================
if FEATURES not in [2, 4]:
    raise ValueError('FEATURES只能为2或4')
results = {}
for graph in graphs:
    results[graph] = {}
    for method in styles:
        file = data_dir / f'{graph.lower()}_f{FEATURES}' / f'{method}_beta.csv'
        frame = pd.read_csv(file)
        # 
        if 'kind' in frame.columns:
            frame = frame[frame['kind'] == 'effective'].copy()
        required = {'split', 'origin_index', 'target_month_index', 'step', 'state', 'mean', 'std'}
        if not required.issubset(frame.columns) or frame.empty:
            raise ValueError(f'{file}: 请读取逐点beta CSV，不是summary文件')
        if not frame['step'].isin([1, 2, 3]).all():
            raise ValueError(f'{file}: step必须为1、2、3')
        if not np.isfinite(frame[['mean', 'std']].to_numpy()).all() or (frame['std'] < 0).any():
            raise ValueError(f'{file}: mean/std无效')
        # 
        frame = frame.sort_values(['split', 'target_month_index', 'state', 'step', 'origin_index'])
        frame = frame.drop_duplicates(['split', 'target_month_index', 'state'], keep='first')
        results[graph][method] = frame

# ==================== 3.  ====================
legend_items = [
    Line2D([0], [0], color=colors['train'], lw=1.8, label='Train'),
    Line2D([0], [0], color=colors['validate'], lw=1.8, label='Validate'),
    Line2D([0], [0], color=colors['test'], lw=1.8, label='Test'),
    *[Line2D([0], [0], color='#666666', ls=style, lw=1.8, label=labels[method])
      for method, style in styles.items()],
    Patch(facecolor='#888888', alpha=0.20, label='Mean ± SD'),
    Line2D([0], [0], color='#666666', marker='^', ls='None', markersize=7, label='Step 2'),
    Line2D([0], [0], color='#666666', marker='s', ls='None', markersize=7, label='Step 3')
]
fig = plt.figure(figsize=(24, 29))
fig.legend(handles=legend_items, loc='upper center', bbox_to_anchor=(0.5, 0.972),
           ncol=5, fontsize=LEGEND_SIZE, frameon=False, columnspacing=2.2)
outer = fig.add_gridspec(7, 4, left=0.065, right=0.985, bottom=0.055,
                        top=0.930, wspace=0.22, hspace=0.17)
last_row_in_column = {
    col: max(i // 4 for i in range(len(states)) if i % 4 == col)
    for col in range(4)
}

# ==================== 4.  ====================
for panel_idx, state in enumerate(states):
    row, col = divmod(panel_idx, 4)
    inner = outer[row, col].subgridspec(2, 1, hspace=0.06)
    ax_top = fig.add_subplot(inner[0])
    ax_bottom = fig.add_subplot(inner[1], sharex=ax_top)
    axes = [ax_top, ax_bottom]
    for ax, graph in zip(axes, graphs):
        for start, end, mode in [(0.5, 48.5, 'train'), (48.5, 60.5, 'validate'), (60.5, 72.5, 'test')]:
            ax.axvspan(start, end, color=colors[mode], alpha=0.10)
        for method, style in styles.items():
            previous_point = None
            for mode in modes:
                frame = results[graph][method]
                d = frame[(frame['state'] == state) & (frame['split'] == mode)].sort_values('target_month_index')
                if d.empty:
                    raise ValueError(f'{graph}/{method}/{mode}/{state}: 没有beta数据')
                
                months = d['target_month_index'].to_numpy() + 1
                mean, std, steps = [d[c].to_numpy() for c in ['mean', 'std', 'step']]
                if previous_point is not None and months[0] == previous_point[0] + 1:
                    pm, pv, ps = previous_point
                    ax.plot([pm, months[0]], [pv, mean[0]], color=colors[mode], ls=style, lw=1.3)
                    ax.fill_between([pm, months[0]], [pv-ps, mean[0]-std[0]],
                                    [pv+ps, mean[0]+std[0]], color=colors[mode], alpha=0.10, linewidth=0)
                
                parts = np.split(np.arange(len(months)), np.where(np.diff(months) > 1)[0] + 1)
                for part in parts:
                    ax.plot(months[part], mean[part], color=colors[mode], ls=style, lw=1.3)
                    ax.fill_between(months[part], mean[part]-std[part], mean[part]+std[part],
                                    color=colors[mode], alpha=0.10, linewidth=0)
                for step, marker in [(2, '^'), (3, 's')]:
                    use = steps == step
                    if np.any(use):
                        ax.scatter(months[use], mean[use], color=colors[mode], marker=marker, s=15, zorder=4)
                previous_point = (months[-1], mean[-1], std[-1])
        ax.text(0.98, 0.92, graph, transform=ax.transAxes,
                ha='right', va='top', fontsize=MODE_SIZE, fontweight='bold')
        ax.set_xlim(0.5, 72.5)
        ax.tick_params(axis='both', labelsize=TICK_SIZE)
        ax.grid(axis='y', alpha=0.18)
        if col == 0:
            ax.set_ylabel(r'$\beta(t)$', fontsize=AXIS_LABEL_SIZE, labelpad=10)
    # 
    y_min = min(ax.get_ylim()[0] for ax in axes)
    y_max = max(ax.get_ylim()[1] for ax in axes)
    y_pad = 0.05 * (y_max-y_min) if y_max > y_min else 0.1
    for ax in axes:
        ax.set_ylim(y_min-y_pad, y_max+y_pad)
    ax_top.set_title(state, fontsize=STATE_SIZE, fontweight='bold', pad=5)
    ax_top.tick_params(axis='x', labelbottom=False)
    ax_bottom.set_xticks(month_ticks)
    ax_bottom.set_xticklabels(month_labels, fontsize=TICK_SIZE)
    if row == last_row_in_column[col]:
        ax_bottom.set_xlabel('Month', fontsize=AXIS_LABEL_SIZE)

# ==================== 5.  ====================
save_dir.mkdir(parents=True, exist_ok=True)
for extension in ['pdf', 'png']:
    path = save_dir / f'f{FEATURES}_beta_27_states_4x7.{extension}'
    fig.savefig(path, dpi=250, bbox_inches='tight')
    plt.close(fig)



######################################################################################
from pathlib import Path

import numpy as np
import pandas as pd
import matplotlib.pyplot as plt


# ==================== 1.  ====================
# 
DATA_DIR = Path('organized_results')
SAVE_DIR = DATA_DIR / 'plots'

SPLIT = 'test'             # 
HORIZON = 'all'            # 

states = [
    'AC', 'AL', 'AM', 'AP', 'BA', 'CE', 'DF', 'ES', 'GO',
    'MA', 'MG', 'MS', 'MT', 'PA', 'PB', 'PE', 'PI', 'PR',
    'RJ', 'RN', 'RO', 'RR', 'RS', 'SC', 'SE', 'SP', 'TO'
]

configs = {
    'adaptive_f2': 'Adaptive · 2 features',
    'dynamic_f2': 'Dynamic · 2 features',
    'adaptive_f4': 'Adaptive · 4 features',
    'dynamic_f4': 'Dynamic · 4 features'
}

methods = {
    'node_input': 'Node input',
    'multiplier': 'Suitability\nmultiplier'
}

metrics = ['MAE', 'RMSE']

plt.rcParams['font.family'] = 'Times New Roman'
plt.rcParams['axes.unicode_minus'] = False

TITLE_SIZE = 36  # 
GROUP_SIZE = 28  # 
LABEL_SIZE = 40  # 
TICK_SIZE = 26   # 
CELL_SIZE = 23   # 


# ==================== 2.  ====================

heatmaps = {
    metric: pd.DataFrame(index=states)
    for metric in metrics
}

for config in configs:
    results = {}

    for method in ['baseline', 'node_input', 'multiplier']:
        path = DATA_DIR / config / f'{method}_metrics.csv'

        df = pd.read_csv(path, dtype={'horizon': str})

        selected = df[
            (df['split'] == SPLIT)
            & (df['horizon'] == str(HORIZON))
            & df['state'].isin(states)
            & df['metric'].isin(metrics)
        ]

             values = selected.pivot(
            index='state',
            columns='metric',
            values='mean'
        ).reindex(index=states, columns=metrics)

        if not np.isfinite(values.to_numpy(dtype=float)).all():
            raise ValueError(
                f'{path}：所选阶段或预测步的数据缺失或非有限值'
            )

        if (values < 0).any().any():
            raise ValueError(
                f'{path}：MAE、RMSE 不应为负值'
            )

        results[method] = values

    
    baseline = results['baseline'].replace(0, np.nan)

    for method in methods:
        improvement = (
            100 * (baseline - results[method]) / baseline
        )

        for metric in metrics:
            heatmaps[metric][
                f'{config}__{method}'
            ] = improvement[metric]


# ==================== 3. ====================
all_values = np.concatenate([
    heatmaps[metric].to_numpy().ravel()
    for metric in metrics
])

finite_values = all_values[np.isfinite(all_values)]

if len(finite_values) == 0:
    raise ValueError(
        '所有改善率均无定义，请检查基线误差'
    )


vmax = max(
    float(np.max(np.abs(finite_values))),
    1.0
)

cmap = plt.get_cmap('RdBu').copy()
cmap.set_bad('#dddddd')


# ==================== 4. ====================
fig, axes = plt.subplots(
    1, 2,
    figsize=(34, 20)
)

fig.subplots_adjust(
    left=0.055,
    right=0.905,
    bottom=0.15,
    top=0.87,
    wspace=0.15
)

split_label = {
    'test': 'Test',
    'validate': 'Validation',
    'train': 'Training'
}[SPLIT]



for panel, (ax, metric) in enumerate(zip(axes, metrics)):
    values = heatmaps[metric].to_numpy(dtype=float)

    image = ax.imshow(
        np.ma.masked_invalid(values),
        cmap=cmap,
        vmin=-vmax,
        vmax=vmax,
        aspect='auto',
        interpolation='nearest'
    )

    column_labels = []

    for col, column in enumerate(heatmaps[metric].columns):
        method = column.split('__')[1]
        improved_count = int((values[:, col] > 0).sum())

        column_labels.append(
            f'{methods[method]}\n{improved_count}/27'
        )

    ax.set_xticks(np.arange(8))
    ax.set_xticklabels(
        column_labels,
        fontsize=TICK_SIZE
    )

    ax.set_yticks(np.arange(27))
    ax.set_yticklabels(
        states,
        fontsize=TICK_SIZE
    )

    ax.tick_params(
        axis='both',
        length=0,
        pad=5
    )

    ax.set_title(
        f'({chr(97 + panel)}) {metric}',
        fontsize=TITLE_SIZE,
        pad=40
    )

    
    for group, label in enumerate(configs.values()):
        ax.text(
            group * 2 + 0.5,
            1.012,
            label,
            transform=ax.get_xaxis_transform(),
            ha='center',
            va='bottom',
            fontsize=GROUP_SIZE
        )

    
    for boundary in [1.5, 3.5, 5.5]:
        ax.axvline(
            boundary,
            color='black',
            lw=1.1
        )

    
    for row in range(27):
        for col in range(8):
            value = values[row, col]

            label = (
                f'{value:+.1f}'
                if np.isfinite(value)
                else 'NA'
            )

            color = (
                'white'
                if np.isfinite(value)
                and abs(value) > 0.6 * vmax
                else 'black'
            )

            ax.text(
                col,
                row,
                label,
                ha='center',
                va='center',
                fontsize=CELL_SIZE,
                color=color
            )

        ax.set_xticks(
        np.arange(-0.5, 8, 1),
        minor=True
    )
    ax.set_yticks(
        np.arange(-0.5, 27, 1),
        minor=True
    )

    ax.grid(
        which='minor',
        color='white',
        linewidth=0.5
    )
    ax.tick_params(
        which='minor',
        bottom=False,
        left=False
    )

axes[0].set_ylabel(
    'State',
    fontsize=LABEL_SIZE
)

colorbar_ax = fig.add_axes([
    0.925, 0.22, 0.012, 0.61
])

colorbar = fig.colorbar(
    image,
    cax=colorbar_ax
)

colorbar.set_label(
    'Error improvement (%)',
    fontsize=LABEL_SIZE
)

colorbar.ax.tick_params(
    labelsize=TICK_SIZE
)



# ==================== 5.  ====================
SAVE_DIR.mkdir(
    parents=True,
    exist_ok=True
)

name = (
    f'{SPLIT}_horizon_{HORIZON}_'
    '27_states_improvement'
)

fig.savefig(
    SAVE_DIR / f'{name}.pdf',
    bbox_inches='tight'
)

fig.savefig(
    SAVE_DIR / f'{name}.png',
    dpi=300,
    bbox_inches='tight'
)

plt.close(fig)

for metric in metrics:
    heatmaps[metric].to_csv(
        SAVE_DIR / f'{name}_{metric}.csv',
        index_label='state',
        encoding='utf-8-sig'
    )



##################################################################
from pathlib import Path

import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
from matplotlib.lines import Line2D
from matplotlib.ticker import MaxNLocator


# ==================== 1.  ====================
DATA_DIR = Path('organized_results')
SAVE_DIR = DATA_DIR / 'plots'

SPLIT = 'test'             # 
HORIZON = 'all'            # 

states = [
    'AC', 'AL', 'AM', 'AP', 'BA', 'CE', 'DF', 'ES', 'GO',
    'MA', 'MG', 'MS', 'MT', 'PA', 'PB', 'PE', 'PI', 'PR',
    'RJ', 'RN', 'RO', 'RR', 'RS', 'SC', 'SE', 'SP', 'TO'
]

configs = {
    'adaptive_f2': 'Adaptive\n2 features',
    'dynamic_f2': 'Dynamic\n2 features',
    'adaptive_f4': 'Adaptive\n4 features',
    'dynamic_f4': 'Dynamic\n4 features'
}

methods = {
    'node_input': 'Node input (NI)',
    'multiplier': 'Suitability multiplier (SM)'
}

colors = {
    'node_input': '#238B45',
    'multiplier': '#E68532'
}

metrics = ['MAE', 'RMSE']

plt.rcParams['font.family'] = 'Times New Roman'
plt.rcParams['axes.unicode_minus'] = False
plt.rcParams['pdf.fonttype'] = 42

TITLE_SIZE = 40    #
LABEL_SIZE = 44    #
TICK_SIZE = 34     #
COUNT_SIZE = 36    #
LEGEND_SIZE = 40   #
POINT_SIZE = 500            # 




X_LIMITS = None


# ==================== 2.  ====================
improvements = {
    metric: pd.DataFrame(index=states)
    for metric in metrics
}

for config in configs:
    results = {}

    for method in ['baseline', 'node_input', 'multiplier']:
        path = DATA_DIR / config / f'{method}_metrics.csv'

        df = pd.read_csv(
            path,
            dtype={'horizon': str}
        )

        selected = df[
            (df['split'] == SPLIT)
            & (df['horizon'] == str(HORIZON))
            & df['state'].isin(states)
            & df['metric'].isin(metrics)
        ]

        values = selected.pivot(
            index='state',
            columns='metric',
            values='mean'
        ).reindex(index=states, columns=metrics)

        if not np.isfinite(values.to_numpy(dtype=float)).all():
            raise ValueError(
                f'{path}：所选阶段或预测步的数据缺失或非有限值'
            )

        if (values < 0).any().any():
            raise ValueError(
                f'{path}：MAE、RMSE 不应为负值'
            )

        results[method] = values

    # 
    baseline = results['baseline'].replace(0, np.nan)

    for method in methods:
        gain = (
            100 * (baseline - results[method]) / baseline
        )

        for metric in metrics:
            improvements[metric][
                f'{config}__{method}'
            ] = gain[metric]


# ==================== 3.  ====================
all_values = np.concatenate([
    improvements[metric].to_numpy().ravel()
    for metric in metrics
])

finite_values = all_values[np.isfinite(all_values)]

if len(finite_values) == 0:
    raise ValueError(
        '所有改善率均无定义，请检查基线误差'
    )

if X_LIMITS is None:
    xmin = min(float(finite_values.min()), 0)
    xmax = max(float(finite_values.max()), 0)

    padding = max(
        (xmax - xmin) * 0.08,
        1.0
    )

    x_limits = (
        xmin - padding,
        xmax + padding
    )

else:
    x_limits = tuple(X_LIMITS)

    if not (x_limits[0] < 0 < x_limits[1]):
        raise ValueError(
            'X_LIMITS应包含0，且左端点小于右端点'
        )

    if (
        finite_values.min() < x_limits[0]
        or finite_values.max() > x_limits[1]
    ):
        raise ValueError(
            'X_LIMITS未覆盖全部改善率，'
            '请扩大范围，避免隐藏极端值'
        )


# ==================== 4.  ====================
fig, axes = plt.subplots(
    2, 4,
    figsize=(34, 32),
    sharex=True,
    sharey=True
)

fig.subplots_adjust(
    left=0.075,
    right=0.985,
    bottom=0.075,
    top=0.88,
    wspace=0.18,
    hspace=0.28
)

y = np.arange(len(states))

offsets = {
    'node_input': 0,
    'multiplier': 0
}

for row, metric in enumerate(metrics):
    for col, (config, title) in enumerate(configs.items()):
        ax = axes[row, col]

        ax.set_axisbelow(True)
        ax.grid(
            axis='y',
            color='#eeeeeb',
            lw=0.7
        )

        
        ax.axvline(
            0,
            color='#777777',
            ls='--',
            lw=1.5,
            zorder=1
        )

        counts = {}

        for method in methods:
            values = improvements[metric][
                f'{config}__{method}'
            ].to_numpy()

            valid = np.isfinite(values)

            ax.scatter(
                values[valid],
                y[valid] + offsets[method],
                s=POINT_SIZE,
                color=colors[method],
                edgecolors='none',
                alpha=0.95,
                zorder=3
            )

            
            counts[method] = int((values > 0).sum())

        
        pair = improvements[metric][[
            f'{config}__node_input',
            f'{config}__multiplier'
        ]].to_numpy()

        undefined_rows = np.flatnonzero(
            ~np.isfinite(pair).any(axis=1)
        )

        for index in undefined_rows:
            ax.text(
                0.97,
                y[index],
                'NA',
                transform=ax.get_yaxis_transform(),
                ha='right',
                va='center',
                color='#999999',
                fontsize=TICK_SIZE
            )

        ax.set_xlim(*x_limits)

        
        ax.set_ylim(
            len(states) - 0.4,
            -0.6
        )

        ax.set_yticks(y)
        ax.set_yticklabels(
            states,
            fontsize=TICK_SIZE
        )

        
        ax.tick_params(
            axis='y',
            labelleft=(col == 0),
            length=3,
            pad=8
        )

        ax.tick_params(
            axis='x',
            labelbottom=True,
            labelsize=TICK_SIZE,
            pad=8
        )

        
        letter = chr(97 + row * 4 + col)

        ax.set_title(
            f'({letter}) {title}',
            fontsize=TITLE_SIZE,
            pad=60
        )

        ax.text(
            0.5,
            1.015,
            f"Improved: NI {counts['node_input']}/27, "
            f"SM {counts['multiplier']}/27",
            transform=ax.transAxes,
            ha='center',
            va='bottom',
            fontsize=COUNT_SIZE
        )

        ax.spines['top'].set_visible(False)
        ax.spines['right'].set_visible(False)

        ax.spines['left'].set_linewidth(1.1)
        ax.spines['bottom'].set_linewidth(1.1)

    
    axes[row, 0].set_ylabel(
        f'{metric}\nState',
        fontsize=LABEL_SIZE,
        labelpad=14
    )

#
axes[0, 0].xaxis.set_major_locator(
    MaxNLocator(nbins=5)
)

fig.supxlabel(
    'Error improvement (%)',
    fontsize=LABEL_SIZE,
    y=0.025
)


# ==================== 5.  ====================
legend_items = [
    Line2D(
        [], [],
        marker='o',
        ls='None',
        markersize=12,
        markerfacecolor=colors[method],
        markeredgecolor='none',
        label=label
    )
    for method, label in methods.items()
]

fig.legend(
    handles=legend_items,
    loc='upper center',
    bbox_to_anchor=(0.53, 0.995),
    ncol=2,
    frameon=False,
    fontsize=LEGEND_SIZE,
    columnspacing=2.5,
    handletextpad=0.5
)


# ==================== 6.  ====================
SAVE_DIR.mkdir(
    parents=True,
    exist_ok=True
)

name = (
    f'{SPLIT}_horizon_{HORIZON}_'
    '27_states_improvement_dot'
)

fig.savefig(
    SAVE_DIR / f'{name}.pdf',
    bbox_inches='tight'
)

fig.savefig(
    SAVE_DIR / f'{name}.png',
    dpi=300,
    bbox_inches='tight'
)

plt.close(fig)

for metric in metrics:
    improvements[metric].to_csv(
        SAVE_DIR / f'{name}_{metric}.csv',
        index_label='state',
        encoding='utf-8-sig'
    )
