############################
import os
import numpy as np
import matplotlib.pyplot as plt
import torch

# ==================== 1.  ====================
out = './output_direct_3month'
data_path = './brazil_dengue_2020_2025.npy'
model = 'MepoGNN'
sample_idx = 0                 # 
plot_year = 2025

save_dir = os.path.join(out, 'graph_plots')
os.makedirs(save_dir, exist_ok=True)

plt.rcParams['font.family'] = 'Times New Roman'
plt.rcParams['axes.unicode_minus'] = False

AXIS_LABEL_SIZE = 20
TICK_SIZE = 12
PANEL_LABEL_SIZE = 20
COLORBAR_LABEL_SIZE = 20
COLORBAR_TICK_SIZE = 12

states = ['AC', 'AL', 'AM', 'AP', 'BA', 'CE', 'DF', 'ES', 'GO', 'MA',
          'MG', 'MS', 'MT', 'PA', 'PB', 'PE', 'PI', 'PR', 'RJ', 'RN',
          'RO', 'RR', 'RS', 'SC', 'SE', 'SP', 'TO']


def month_label(index):
    return f'{2020 + index // 12}-{index % 12 + 1:02d}'


def draw_matrix(ax, matrix, panel_label, vmax):
       im = ax.imshow(
        matrix,
        cmap='Blues',
        vmin=0,
        vmax=vmax,
        aspect='equal',
        interpolation='nearest'
    )

    ax.set_xticks(np.arange(27))
    ax.set_yticks(np.arange(27))
    ax.set_xticklabels(states, rotation=90, fontsize=TICK_SIZE)
    ax.set_yticklabels(states, fontsize=TICK_SIZE)
    ax.set_xlabel('Destination state', fontsize=AXIS_LABEL_SIZE)
    ax.set_ylabel('Origin state', fontsize=AXIS_LABEL_SIZE)
    ax.tick_params(axis='both', length=3, width=0.8)

    ax.text(
        -0.02, 1.01, panel_label,
        transform=ax.transAxes,
        ha='left',
        va='bottom',
        fontsize=PANEL_LABEL_SIZE,
        fontweight='bold',
        clip_on=False
    )
    return im


def format_colorbar(cbar, label):
    cbar.ax.tick_params(labelsize=COLORBAR_TICK_SIZE)
    cbar.set_label(label, fontsize=COLORBAR_LABEL_SIZE, labelpad=9)


def set_colorbar_height(fig, cbar, height, center_y):
    fig.canvas.draw()
    fig.set_layout_engine('none')

    pos = cbar.ax.get_position()
    cbar.ax.set_box_aspect(None)
    cbar.ax.set_position([
        pos.x0,
        center_y - height / 2,
        pos.width,
        height
    ])


# ==================== 2.  ====================
data = np.load(data_path, allow_pickle=True).item()
od = np.asarray(data['od'], dtype=np.float32)

if od.shape != (72, 27, 27):
    raise ValueError('od 的形状应为 (72, 27, 27)')
if not np.isfinite(od).all() or (od < 0).any():
    raise ValueError('od 必须为非负有限数值')

checkpoint = torch.load(
    os.path.join(out, f'{model}_od.pkl'),
    map_location='cpu',
    weights_only=True
)
state_dict = checkpoint['state_dict']

if 'inc_init' not in state_dict:
    raise ValueError('当前 checkpoint 缺少 Dynamic 模式的 inc_init')

weights = torch.softmax(
    state_dict['inc_init'], dim=1
).detach().cpu().numpy()

pred_len, obs_len = weights.shape

origins = np.load(
    os.path.join(out, f'{model}_test_origins.npy')
).reshape(-1).astype(int)

if not 0 <= sample_idx < len(origins):
    raise ValueError(f'sample_idx 应在 0 到 {len(origins) - 1} 之间')

q_path = os.path.join(out, f'{model}_test_q_sir.npy')
q_all = np.load(q_path) if os.path.isfile(q_path) else None

if q_all is not None and q_all.shape != (len(origins), pred_len, 27, 27):
    raise ValueError('test_q_sir 的形状与窗口或预测步数不一致')


def get_window_q(row, step):
    if q_all is not None:
        return np.asarray(q_all[row, step])

    origin = origins[row]
    if origin < obs_len or origin + pred_len > len(od):
        raise ValueError(f'第 {row} 个窗口超出数据范围')

    history_q = od[origin - obs_len:origin]
    return np.einsum('l,lij->ij', weights[step], history_q)


# ==================== 3.  ====================
q_steps = np.stack([
    get_window_q(sample_idx, step)
    for step in range(pred_len)
])

if not np.isfinite(q_steps).all() or (q_steps < 0).any():
    raise ValueError('预测 q 必须为非负有限数值')

g_mean = q_steps.mean(axis=0)

g_fwd = g_mean / np.maximum(
    g_mean.sum(axis=1, keepdims=True), 1e-6
)

g_transpose = g_mean.T
g_bwd = g_transpose / np.maximum(
    g_transpose.sum(axis=1, keepdims=True), 1e-6
)

g_vmax = max(float(g_fwd.max()), float(g_bwd.max()), 1e-12)

fig, axes = plt.subplots(
    1, 2, figsize=(14, 6), constrained_layout=True
)

im = draw_matrix(axes[0], g_fwd, '(a)', g_vmax)
draw_matrix(axes[1], g_bwd, '(b)', g_vmax)

cbar = fig.colorbar(
    im, ax=list(axes),
    shrink=0.8,
    label='Normalized weight'
)
format_colorbar(cbar, 'Normalized weight')

fig.canvas.draw()
heatmap_pos = axes[0].get_position()
set_colorbar_height(
    fig, cbar,
    height=heatmap_pos.height,
    center_y=(heatmap_pos.y0 + heatmap_pos.y1) / 2
)

tag = f'test_window_{sample_idx}'
fig.savefig(
    os.path.join(save_dir, f'GCN_adjacency_{tag}.png'),
    dpi=300, bbox_inches='tight'
)
fig.savefig(
    os.path.join(save_dir, f'GCN_adjacency_{tag}.pdf'),
    bbox_inches='tight'
)
plt.show()
plt.close(fig)


# ==================== 4.  ====================
selected = []

for month in range(1, 13):
    target = (plot_year - 2020) * 12 + month - 1

    candidates = np.where(
        (origins <= target) &
        (target < origins + pred_len)
    )[0]

    if len(candidates) == 0:
        raise ValueError(f'测试窗口无法覆盖 {plot_year}-{month:02d}')

    row = int(candidates[np.argmax(origins[candidates])])
    step = int(target - origins[row])
    q_month = get_window_q(row, step)

    if q_month.shape != (27, 27):
        raise ValueError(f'{month_label(target)} 的 q 形状不是 (27, 27)')
    if not np.isfinite(q_month).all() or (q_month < 0).any():
        raise ValueError(f'{month_label(target)} 的 q 包含无效数值')

    selected.append((target, step, q_month))

monthly_vmax = max(
    max(float(q_month.max()) for _, _, q_month in selected),
    1e-12
)

fig, axes = plt.subplots(
    4, 3,
    figsize=(22, 29),
    constrained_layout=True
)

for i, (target, step, q_month) in enumerate(selected):
    ax = axes.flat[i]
    panel_label = f'({chr(ord("a") + i)})'
    im = draw_matrix(ax, q_month, panel_label, monthly_vmax)

    ax.xaxis.label.set_fontsize(24)  # Destination state
    ax.yaxis.label.set_fontsize(24)  # Origin state
    ax.texts[-1].set_fontsize(24)  # 
    

cbar = fig.colorbar(
    im,
    ax=list(axes.flat),
    shrink=0.2
)

cbar.ax.tick_params(labelsize=24)  # 
cbar.set_label(
    r'Mobility rate $q_{ij}$',
    fontsize=24,                    # 
    labelpad=16
)


fig.canvas.draw()
top = axes[0, 0].get_position().y1
bottom = axes[-1, 0].get_position().y0
one_heatmap_height = axes[1, 0].get_position().height

set_colorbar_height(
    fig, cbar,
    height=one_heatmap_height * 1.5,
    center_y=(top + bottom) / 2
)

fig.savefig(
    os.path.join(save_dir, f'SIR_q_{plot_year}_12months_4x3.png'),
    dpi=300, bbox_inches='tight'
)
fig.savefig(
    os.path.join(save_dir, f'SIR_q_{plot_year}_12months_4x3.pdf'),
    bbox_inches='tight'
)
plt.show()
plt.close(fig)




################################################################################
import os
import numpy as np
import matplotlib.pyplot as plt
import torch

# ==================== 1.  ====================
out = './output_direct_3month'                    
checkpoint_path = os.path.join(out, 'MepoGNN_od.pkl')  

plt.rcParams['font.family'] = 'Times New Roman'
plt.rcParams['axes.unicode_minus'] = False

checkpoint = torch.load(checkpoint_path, map_location='cpu')
state_dict = checkpoint['state_dict']

if 'inc_init' not in state_dict:
    raise ValueError(
        '该 checkpoint 没有 inc_init。'
        '只有 Dynamic 图可以绘制此时间权重矩阵，Adaptive 图没有此参数。'
    )

# ==================== 2. ====================
incidence = torch.softmax(
    state_dict['inc_init'], dim=1
).detach().cpu().numpy()            #

pred_len, obs_len = incidence.shape


# ==================== 3.  ====================
vmin = float(incidence.min())  #
vmax = float(incidence.max())

if vmax == vmin:
    vmax = vmin + 1e-6

# ==================== 4.  ====================
fig, ax = plt.subplots(figsize=(10, 4.5))

im = ax.imshow(     
    incidence,
    cmap='Blues',   #
    aspect='auto',  #
    vmin=vmin,
    vmax=vmax
)

row_labels = [f't+{i + 1}' for i in range(pred_len)]
col_labels = [
    f't-{obs_len - 1 - j}' if j < obs_len - 1 else 't'
    for j in range(obs_len)
]

ax.set_xticks(np.arange(obs_len))
ax.set_yticks(np.arange(pred_len))           #
ax.set_xticklabels(col_labels, fontsize=18)
ax.set_yticklabels(row_labels, fontsize=18)

threshold = vmin + 0.6 * (vmax - vmin)

for i in range(pred_len):
    for j in range(obs_len):
        color = 'white' if incidence[i, j] > threshold else 'black'

        ax.text(
            j, i, f'{incidence[i, j]:.3f}',
            ha='center',
            va='center',
            color=color,
            fontsize=18
        )

# ==================== 5.  ====================
max_row, max_col = np.unravel_index(
    np.argmax(incidence), incidence.shape
)

# 
month_gap = (obs_len - 1 - max_col) + (max_row + 1)

# 
ax.scatter(
    max_col + 0.25,
    max_row - 0.25,
    color='gold',
    s=130,
    marker='*',
    edgecolors='black',
    linewidth=1
    #label=f'Max weight: {month_gap}-month gap'
)

ax.set_xlabel('Historical month', fontsize=22)
ax.set_ylabel('Forecast month', fontsize=22)


cbar = fig.colorbar(im, ax=ax)
cbar.set_label('Weight', fontsize=18)
cbar.ax.tick_params(labelsize=18)

# ==================== 6.  ====================
fig.tight_layout()

save_path = os.path.join(out, 'time_weight_matrix_3month_blue.png')
fig.savefig(save_path, dpi=300, bbox_inches='tight')

plt.show()
plt.close(fig)





#######################################################################
import os
import numpy as np
import matplotlib.pyplot as plt
import torch

# ==================== 1.  ====================
out = './Baseline model/Adaptive/output_direct_3month_Adaptive'
model = 'MepoGNN'

save_dir = os.path.join(out, 'graph_plots')
os.makedirs(save_dir, exist_ok=True)

plt.rcParams['font.family'] = 'Times New Roman'
plt.rcParams['axes.unicode_minus'] = False

AXIS_LABEL_SIZE = 22 
TICK_SIZE = 11         
PANEL_LABEL_SIZE = 20  
COLORBAR_LABEL_SIZE = 15 
COLORBAR_TICK_SIZE = 14 

states = ['AC', 'AL', 'AM', 'AP', 'BA', 'CE', 'DF', 'ES', 'GO', 'MA',
          'MG', 'MS', 'MT', 'PA', 'PB', 'PE', 'PI', 'PR', 'RJ', 'RN',
          'RO', 'RR', 'RS', 'SC', 'SE', 'SP', 'TO']

# ==================== 2.  ====================
checkpoint = torch.load(
    os.path.join(out, f'{model}_od.pkl'),
    map_location='cpu',
    weights_only=True
)
state_dict = checkpoint['state_dict']

if 'inc_init' in state_dict or 'g_rescaled' not in state_dict:
    raise ValueError('请使用最新平均 q 初始化的 Adaptive checkpoint。')

if 'commuter' not in state_dict:
    raise ValueError('checkpoint 中缺少训练期平均 q：commuter。')

mean_q = state_dict['commuter'].detach().cpu().numpy()
log_weights = state_dict['g_rescaled'].detach().cpu().numpy()

if mean_q.shape != (27, 27) or log_weights.shape != (27, 27):
    raise ValueError('两个矩阵的形状必须都是 (27, 27)。')

if not np.isfinite(mean_q).all() or (mean_q < 0).any():
    raise ValueError('平均 q 必须是有限的非负数。')

if not np.isfinite(log_weights).all():
    raise ValueError('学到的图参数包含 NaN 或无穷值。')

# ==================== 3.  ====================
q_initial = np.maximum(mean_q, 1e-8)
A_initial = q_initial / q_initial.sum(axis=1, keepdims=True)

A_learned = torch.softmax(
    state_dict['g_rescaled'], dim=1
).detach().cpu().numpy()

difference = A_learned - A_initial

# ==================== 4.  ====================
weight_max = max(float(A_initial.max()), float(A_learned.max()), 1e-12)
diff_max = max(float(np.abs(difference).max()), 1e-12)

fig, axes = plt.subplots(
    1, 3,
    figsize=(14, 6),
    constrained_layout=True
)

matrices = [A_initial, A_learned, difference]
panel_labels = ['(a)', '(b)', '(c)']
images = []

for i, (ax, matrix) in enumerate(zip(axes, matrices)):
    im = ax.imshow(
        matrix,
        cmap='Blues' if i < 2 else 'RdBu_r',
        vmin=0 if i < 2 else -diff_max,
        vmax=weight_max if i < 2 else diff_max,
        interpolation='nearest',
        aspect='equal'
    )
    images.append(im)

    ax.text(
        -0.02, 1.01,
        panel_labels[i],
        transform=ax.transAxes,
        ha='left',
        va='bottom',
        fontsize=PANEL_LABEL_SIZE,
        fontweight='bold',
        color='black',
        clip_on=False,
        zorder=10
    )

    ax.set_xticks(np.arange(27))
    ax.set_yticks(np.arange(27))
    ax.set_xticklabels(states, rotation=90, fontsize=TICK_SIZE)
    ax.set_yticklabels(states, fontsize=TICK_SIZE)

    ax.set_xlabel('Destination state', fontsize=AXIS_LABEL_SIZE)
    ax.set_ylabel('Origin state', fontsize=AXIS_LABEL_SIZE)
    ax.tick_params(axis='both', length=3, width=0.8)

cbar_weights = fig.colorbar(
    images[0],
    ax=list(axes[:2]),
    shrink=0.78,
    label='Normalized weight'
)
cbar_weights.ax.tick_params(labelsize=COLORBAR_TICK_SIZE)
cbar_weights.set_label(
    'Normalized weight',
    fontsize=COLORBAR_LABEL_SIZE,
    labelpad=9
)

cbar_difference = fig.colorbar(
    images[2],
    ax=axes[2],
    shrink=0.78,
    label='Change in normalized weight'
)
cbar_difference.ax.tick_params(labelsize=COLORBAR_TICK_SIZE)
cbar_difference.set_label(
    'Change in normalized weight',
    fontsize=COLORBAR_LABEL_SIZE,
    labelpad=9
)

fig.canvas.draw()
fig.set_layout_engine('none')

for cbar, reference_ax in [
    (cbar_weights, axes[0]),
    (cbar_difference, axes[2])
]:
    heatmap_pos = reference_ax.get_position()
    colorbar_pos = cbar.ax.get_position()

    cbar.ax.set_box_aspect(None)
    cbar.ax.set_position([
        colorbar_pos.x0,
        heatmap_pos.y0,
        colorbar_pos.width,
        heatmap_pos.height
    ])

# ==================== 5.  ====================
png_path = os.path.join(
    save_dir, 'Adaptive_initial_learned_difference.png'
)
pdf_path = os.path.join(
    save_dir, 'Adaptive_initial_learned_difference.pdf'
)

fig.savefig(png_path, dpi=600, bbox_inches='tight')
fig.savefig(pdf_path, bbox_inches='tight')
plt.show()
plt.close(fig)
