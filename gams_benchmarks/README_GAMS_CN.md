# GAMS 物理日循环基准

本文件夹包含 empty、half、full 三种初始库存下的 PPC、Cournot、Cartel，共9个模型。

共同物理条件：

- 第1小时库存为对应初始值；
- `lev(t+1)=lev(t)-b(t)`；
- 单小时动作满足流量上限；
- 库存在 `[0,L*W]`；
- 第24小时动作执行后满足 `lev('t_24',i)-b('t_24',i)=init_lev(i)`；
- 第24小时回库动作正常计入价格、利润和福利；
- 日内不折扣。

GAMS只选择物理可行动作，因此其动作对应Q-learning中的 executed action，不需要submitted action、越界惩罚、启发项或CF。

每个状态文件夹自带所需的 `data.xlsx` 和 `data.txt`。运行顺序见 `RUN_ORDER_CN.txt`。
