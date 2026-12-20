# 蜂巢百工（HiveTools_Lisp）命名规则

> 日期：2026-12-12

## 总则

所有名称都要遵循驼峰规则。

## 1. 参数和变量命名

- endParm：默认格式，首字母必须小写。
- pt_lst：集合类型加 _lst 后缀。

## 2. 全局变量命名

- 全局变量加 htg_ 前缀。
- 注意与函数的区别，变量使用下划线连接。

## 3. 全局函数命名

- 全局函数加 HT- 前缀，形如 HT-Get-CurvePts。
- 注意与变量的区别，函数中间用短横线连接。

## 4. 迭代器变量

- 单字母 a ～ z 留作迭代器变量使用。

## 5. 特殊前缀

若想要某个变量名称在自动生成或统一管理时出现在最前面，可以考虑加 $ 或 * 前缀，因为它们的 ASCII 编码值较小。

## 常用变量名或前缀
```text
变量简写 全称            说明
app       applation       应用程序
doc       document        文档
doc_lst   document list   文档列表
db        database        数据库
ms        modelSpace      模型空间
ps        paperSpace      图纸空间
tab       table           符号表
rcd       record          符号表记录
blk       block           块
btab      blockTable      块表
ss        selectionSet    选择集
ent       entity          实体
cur       current         当前
lay       layer           图层
ang       angle           角度（十进制）
rad       radian          弧度
pt        point           点
pts       points          点集
vt        vertex          顶点
vc        vector          向量
obj       object          对象
en        ename           图元名
var       variable        变量名
val       value           值
lst       list            链表/列表/数组
pt_lst    pointList       点表
obj_lst   objectList      对象列表
en_lst    enameList       图元名列表
bFlag     booleanFlag     布尔标识
str       string          字符串
sPath     stringPath      字符串路径
sName     StringName      字符串名称
ret       return          返回值
tol       tolerance       公差/误差
dis       distance        距离
mat       matrix          矩阵
num       number          数值
sep       separator       间隔符
``
