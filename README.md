# eAlpha101

[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)

> eQuant-R 因子层 — WorldQuant 101 Alpha 因子引擎

---

## 在 eQuant 生态中的角色

| | |
|---|---|
| **层级** | 因子层（Alpha 因子） |
| **上游依赖** | eTTR（核心：依赖其 `ts_sum`, `ts_rank`, `correlation`, `decay_linear` 等时序原语） |
| **下游调用** | eFactorCraft, eBacktestCraft |
| **生态定位** | 与 eTTR（技术指标）、eClassic（经典因子）并列构成因子层的三大支柱。100+ Alpha 因子的标准化实现，输出长格式面板数据可直接进入 eFactorCraft 做预处理/IC/IR/分层回测，或进入 eBacktestCraft 做策略回测 |

```
eAlpha101 (因子层: 101 Alpha 因子)
  ├── 依赖 eTTR 时序原语 (ts_sum, ts_rank, covariance, decay_linear ...)
  ├── 完整复现 WorldQuant 101 Alphas (add_alpha001 ~ add_alpha101)
  ├── 内置工具: adv() 平均成交额
  └── 被依赖: eFactorCraft → eBacktestCraft
```

---

# 一、中文说明

## 项目简介
**eAlpha101** 是一款用于高效计算 **WorldQuant 101 个经典量化 Alpha 因子** 的 R 工具包。
基于 `data.table`、`eTTR`、`xts` 高性能引擎构建，支持股票、期货等多品种面板数据快速运算。
全系列 `add_alpha*()` 函数**共用统一参数架构、统一输出格式**，可无缝对接 `eFactor` 工具链，直接用于 IC 分析、分位数回测、行业中性、多因子组合等下游流程。

## 核心设计思路
1. **统一参数架构**：所有 `add_alpha*()` 因子函数共用一套标准参数，学习成本低、调用风格一致。
2. **多周期批量运算**：支持滚动周期批量计算，一行代码生成多周期因子。
3. **时序安全自动校验**：自动按品种分组、按日期排序，杜绝串码、乱序等致命问题。
4. **高性能计算**：底层基于 `data.table` 向量化运算，速度远超传统循环实现。
5. **标准输出格式**：输出结构与 `eClassic`、`eFactorCraft` 完全兼容，支持链式调用。
6. **开箱即用**：101 个 Alpha 公式严格复现论文，无需自行推导表达式。

## 全系列通用参数（所有 add_alpha* 函数通用）
| 参数名 | 说明 | 默认值 |
|----|----|----|
| data | 面板数据（必须包含 date、code、close、returns 等字段） | 必填 |
| close_col | 收盘价字段 | "close" |
| returns_col | 日收益率字段 | "returns" |
| open_col | 开盘价 | "open" |
| high_col | 最高价 | "high" |
| low_col | 最低价 | "low" |
| volume_col | 成交量 | "volume" |
| vwap_col | vwap 价格 | "vwap" |
| new_col | 因子列名前缀 | 函数默认 |
| append | 是否将因子合并到原数据 | TRUE |
| na.pad | 初期是否保留 NA | TRUE |

## 核心功能
- 完整复现 **WorldQuant 101 Alphas** 公式因子
- 支持股票、期货、ETF 等多资产面板数据
- 内置 `adv()` 平均成交额工具函数
- 输出可直接用于 IC、IR、分位数回测、行业中性化
- 与 `eClassic`、`eFactorCraft` 生态完全互通

## 内置数据集
`alpha_sim_data`
模拟股票行情数据，包含：
- date, code, open, high, low, close, adjusted, volume, vwap, returns

## 安装
```r
remotes::install_github("dengyishuo/eAlpha101")
```

## 快速上手
```r
library(eAlpha101)

data(alpha_sim_data)

# 计算 20 日平均成交额
data <- adv(alpha_sim_data, n = 20)

# 计算 Alpha001
result <- add_alpha001(
  data,
  close_col = "adjusted",
  returns_col = "returns"
)

head(result$alpha001)
```

## 运行环境
- R >= 3.5.0
- 依赖：data.table, xts, eTTR, zoo

## 相关包

- [eTTR](../eTTR/) — 核心依赖，提供时序计算原语
- [eClassic](../eClassic/) — 经典因子（同属因子层）
- [eFactorCraft](../eFactorCraft/) — 因子工程，消费 Alpha 因子做预处理和评价

## 作者
邓一硕
GitHub：dengyishuo

---

# 二、English Version

## Project Introduction
**eAlpha101** is an R package for computing the **101 quantitative Alpha factors** from WorldQuant's classic research paper.
Built on high-performance backends including `data.table`, `eTTR`, and `xts`, it supports fast factor generation for stocks, futures, and other instruments.

All `add_alpha*()` functions follow **unified parameters and output structure**, and can be directly integrated with the `eFactor` ecosystem for IC analysis, quantile portfolios, industry neutralization, and multi-factor modeling.

## Core Design Philosophy
1. **Unified API**: All alpha functions share consistent parameters.
2. **Multi-period batch computation**: Efficient rolling window calculation.
3. **Time-series safety**: Auto-group by asset and sort by date.
4. **High-performance**: Vectorized calculation powered by data.table.
5. **Standardized output**: Fully compatible with eFactor ecosystem.
6. **Paper-accurate**: Strict replication of the original 101 Alphas.

## Universal Shared Parameters (All add_alpha* Functions)
| Argument | Description | Default |
|----|----|----|
| data | Panel data with date, code, prices, and returns | Required |
| close_col | Close price column | "close" |
| returns_col | Daily return column | "returns" |
| open_col | Open price | "open" |
| high_col | High price | "high" |
| low_col | Low price | "low" |
| volume_col | Trading volume | "volume" |
| vwap_col | VWAP price | "vwap" |
| new_col | Column prefix for alpha factors | Function default |
| append | Merge alpha to original data | TRUE |
| na.pad | Keep NA for insufficient observations | TRUE |

## Key Features
- Complete implementation of **WorldQuant 101 Alphas**
- Multi-asset support: stocks, futures, ETFs, etc.
- Built-in `adv()` for average dollar volume
- Directly usable for IC, IR, quantile backtesting
- Fully compatible with `eClassic` and `eFactorCraft`

## Built-in Dataset
`alpha_sim_data`
Simulated stock data including:
date, code, open, high, low, close, adjusted, volume, vwap, returns

## Installation
```r
remotes::install_github("dengyishuo/eAlpha101")
```

## Quick Example
```r
library(eAlpha101)

data(alpha_sim_data)

# Add 20-day average dollar volume
data <- adv(alpha_sim_data, n = 20)

# Compute Alpha #001
result <- add_alpha001(
  data,
  close_col = "adjusted",
  returns_col = "returns"
)

head(result$alpha001)
```

## Requirements
- R >= 3.5.0
- Packages: data.table, xts, eTTR, zoo

## License
MIT © Deng Yishuo

## Author
Yishuo Deng
GitHub: dengyishuo
