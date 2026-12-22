# 中文硕士论文写作 Skills（四项）

本目录为四款 GitHub Skill 的**固定版本源码引用**与**本地打包工具**。为保留原作者来源和避免把未明确授权的内容重新发布，本仓库以 Git submodule（Git 子模块）引用原仓库；**这里并没有预先上传四个 ZIP**。

| 独立 Skill | 原始仓库 | 仓库内子目录 | 用途 |
|---|---|---|---|
| `engineering-thesis-writing-zh` | [LiuZeyu1119/chinese-thesis-writing-skills](https://github.com/LiuZeyu1119/chinese-thesis-writing-skills) | `skills/engineering-thesis-writing-zh` | 硕士论文正文起草 |
| `thesis-polish` | [lmcggg/graduate-thesis-polish-and-write-skill](https://github.com/lmcggg/graduate-thesis-polish-and-write-skill) | `thesis-polish` | 中文语言润色 |
| `chinese-academic-writing-cn` | [Findddx/codex-cn-paper-skills](https://github.com/Findddx/codex-cn-paper-skills) | `chinese-academic-writing-cn` | 学术论证与引用检查 |
| `academic-paper-writing-zh` | [Eso50131/Academic_Paper_Skills_Kit_ZH_v1.0.1](https://github.com/Eso50131/Academic_Paper_Skills_Kit_ZH_v1.0.1) | `skills/academic-paper-writing-zh` | 简体中文科技论文写作 |

## 下载全部四项

```bash
git clone --recurse-submodules https://github.com/amber822705-cmd/Zcunchu.git
cd Zcunchu
python3 thesis-skills/package_skills.py
```

若已经克隆过本仓库，请先执行：

```bash
git submodule update --init --recursive
python3 thesis-skills/package_skills.py
```

生成文件位于 `thesis-skills/dist/`：

- `engineering-thesis-writing-zh.zip`
- `thesis-polish.zip`
- `chinese-academic-writing-cn.zip`
- `academic-paper-writing-zh.zip`
- `chinese-masters-thesis-skills-bundle.zip`（四项合集）
- `SHA256SUMS.txt`

所有 ZIP 只包含已选的 Skill 本体及其配套参考文件；打包不会执行上游脚本。源仓库版本由子模块 Git SHA 固定，可复现。

## 许可证及使用注意

- `LiuZeyu1119/chinese-thesis-writing-skills` 与 `lmcggg/graduate-thesis-polish-and-write-skill`：上游声明 MIT，打包时保留许可证及适用的 NOTICE 文件。
- `Findddx/codex-cn-paper-skills` 与 `Eso50131/Academic_Paper_Skills_Kit_ZH_v1.0.1`：目前未查到明确的根目录许可证。本仓库仅用子模块指向原作者源代码，不表示这些文件可自由再分发或商业使用。个人使用前应核对作者发布的条款。

此处只是源码备份入口和打包机制，不意味着 Skill 已自动安装到 ChatGPT。不同客户端/Agent 对 Skill 的导入方式可能不同。
