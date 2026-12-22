# 中文硕士论文四阶段写作流程

本目录包含四个原始 Skill 的**固定版本 Git 子模块**，以及整合它们的总控 Skill。由于原作者的许可情况各异，本仓库并不直接复制没有明确再分发授权的源码。

## 固定写作顺序

1. `engineering-thesis-writing-zh` 起草中文正文。
2. `thesis-polish` 修改中文学位论文语言。
3. `chinese-academic-writing-cn` 检查逻辑与证据。
4. `academic-paper-writing-zh` 校对术语与学术规范。

总控 Skill：`.agents/skills/chinese-masters-thesis-pipeline/SKILL.md`。

## 一键安装（Codex）

```bash
git clone --recurse-submodules https://github.com/amber822705-cmd/Zcunchu.git
cd Zcunchu
python3 thesis-skills/install_skills.py --scope repo
```

如果已经克隆过仓库，先运行 `git submodule update --init --recursive`。

`--scope repo` 把四个 Skill 放在当前项目 `.agents/skills/`；总控 Skill 已在此目录。
`--scope user` 安装到当前操作系统用户的 `~/.agents/skills/`，供支持该目录的 Codex 会话使用。
若目标目录已经存在，默认跳过，不覆盖；确需覆盖时添加 `--force`。

重启 Codex 后调用：

```text
$chinese-masters-thesis-pipeline
请按照中国自然科学类硕士学位论文规范，为我的红树林生态系统多功能性研究撰写绪论，并依次完成语言、逻辑与术语审校。
```

**重要：**当前仓库提供的是正式的 Codex Skill 文件及安装脚本；GitHub 提交本身不会远程安装到你的个人电脑，也不会自动安装到 ChatGPT Plus。

## 四项源码

| 名称 | 原仓库 | 上游相对目录 |
|---|---|---|
| engineering-thesis-writing-zh | [LiuZeyu1119/chinese-thesis-writing-skills](https://github.com/LiuZeyu1119/chinese-thesis-writing-skills) | `skills/engineering-thesis-writing-zh` |
| thesis-polish | [lmcggg/graduate-thesis-polish-and-write-skill](https://github.com/lmcggg/graduate-thesis-polish-and-write-skill) | `thesis-polish` |
| chinese-academic-writing-cn | [Findddx/codex-cn-paper-skills](https://github.com/Findddx/codex-cn-paper-skills) | `chinese-academic-writing-cn` |
| academic-paper-writing-zh | [Eso50131/Academic_Paper_Skills_Kit_ZH_v1.0.1](https://github.com/Eso50131/Academic_Paper_Skills_Kit_ZH_v1.0.1) | `skills/academic-paper-writing-zh` |

## 打包

```bash
python3 thesis-skills/package_skills.py
```

生成的四个独立 ZIP 和一个合集 ZIP 位于 `thesis-skills/dist/`，可用于支持导入的环境。打包不会执行上游脚本。

## 许可证

前两项上游声明 MIT；后两项目前未查到明确根目录许可证，本仓库仅固定来源，不代表获得了进一步再分发或商业使用授权。用户应自行核实原作者条款。

学校/学院正式论文规范优先于通用 Skill 建议。Skill 不替代文献、统计结果与学术诚信核验。
