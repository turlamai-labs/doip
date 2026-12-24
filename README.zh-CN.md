# doip — 纯 Racket 的 DoIP（ISO 13400-2）

[English](README.md) · **中文**

`doip` 是家族 DoIP 包：车用以太网诊断传输层，家族的 ECU 工具——工作
台与刷写器——共用，同一根线进车。自 FlashPilot 实测实现抽取，wire 已
解缠绕：刷写引擎与 UDS 处理器留在产品侧。

当前交付：

- **`doip/frame`**——ISO 13400-2 帧编解码（版本 0x02/反码 0xFD、8 字节
  大端头）、半包解码与重组提示、诊断消息/路由激活/车辆识别构造器、
  载荷类型与路由码的名字面。
- **`doip/wire`**——带缓冲的 TCP 帧读写器、诊断客户端（TCP 连接 + 路
  由激活握手、诊断交换自动应答 alive-check、负确认上浮）与 UDP 车辆
  发现（先回环单播后局域网广播，全程尽力而为）。**每次接收都带明确
  期限**——无预算的阻塞端口读在丢回复时挂死座位（这是家族在 ISO-TP
  上交过学费的洞）。
- **`doip/sim`**——模拟 DoIP 实体：应答 UDP 发现、每连接一次路由激
  活、经**注入的处理器**服务诊断（`请求 → (响应 . 延迟ms)`，`#f` 沉
  默）。`#:close-on-reset?` 实体在 EcuReset 时带走 TCP 链路并在窗口
  期内拒连——ECU 重启进 boot loader 验镜像的模型。
- **`doip/channel`**——重连通道：连接 + 激活一次，诊断消息上跑 UDS
  （`doip-channel-request` 驱动 diag 包的 UDS 客户端）；连接级错误在
  全新客户端里重试**整条往返**；UDS 失败直穿给产品策略。

中立面纪律（家族规矩）：

- 错误在包边界抛 `exn:fail:doip`；产品包裹为自家稳定键。
  `doip-connection-error?` 区分传输死亡（可重试）与协议应答（永不
  在此重试）。

## 安装

```sh
raco pkg install git+https://github.com/turlamai-labs/doip.git
```

依赖家族 [`diag`](https://github.com/turlamai-labs/diag) 包（UDS 客户端
对）。

## 许可

AGPL-3.0（见 [LICENSE](LICENSE)）。
