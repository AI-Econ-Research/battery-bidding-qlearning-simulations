# 更新逻辑与一致性检查

## 一、实际动作更新

### 未越界

1. 三个主体从终端可达动作集合中选择submitted action；
2. submitted action等于executed action；
3. executed-action组合生成价格、利润、福利和下一价格状态；
4. 第1—23小时按`利润 + delta × 下一小时最大Q`更新；
5. 第24小时future固定为0。

### 至少一个主体越界

1. submitted action仍是被处罚的Q单元及下一期action公共信息；
2. 库存截断形成executed action；
3. executed-action组合生成现实价格、利润和下一价格状态；
4. 越界主体submitted Q单元写入罚值；
5. 未越界主体按现实利润正常更新。

## 二、反事实更新

### 三方均未越界

对每个物理可行且终端可达的未选动作：

1. 根据候选供给相对executed action的变化方向，确定候选价格只能位于实际价格的低价侧或高价侧；
2. 根据候选动作正负号，判断当前价格计算的候选利润是上界还是下界；
3. 候选下一库存和previous submitted action精确确定；
4. 候选下一价格只知道兼容标签集合；
5. 上界使用兼容价格集合上的最大continuation；下界使用最小continuation；
6. 仅在旧Q违反单侧界时进行稀疏更新。

第24小时future为0，CF界只包含当期利润界。

### 有主体越界

- 越界主体：chosen submitted action获得惩罚；同方向、更极端且同样越界的候选可传播惩罚；其余动作不做利润CF；
- 未越界主体：可使用executed-action现实价格继续做上述单调CF；
- 已处于罚值的Q单元不会被利润CF抬高。

## 三、性能实现

没有新增全Q包络缓存。新增内容仅为：

1. 建立市场数组时预计算24个小时的价格标签排序和低/高价侧标签集合；
2. 每个候选动作生成一个最多`12×9`长度的Q线性索引向量；
3. 一次读取该小切片并取`max/min`；
4. CF仍只返回受影响Q单元的索引和值。

No-CF配置不会执行候选价格小切片读取。

## 四、状态和基准一致性

- action公共信息：submitted action；
- level信息：真实物理库存；
- 价格状态：executed-action组合形成的价格类别；
- GAMS基准：24小时物理闭合、delta=1的单日问题；
- Q-learning：同样物理闭合，且Bellman在第24小时终止。
