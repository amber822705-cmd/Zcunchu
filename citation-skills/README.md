# 文献引用 Skills 管理

核验日期：2026-12-23。面向中国硕士毕业论文、开题报告、科研项目书（生态学、红树林 EMF）。

- sources.lock.json：七项固定提交、SKILL.md 路径、Git blob SHA、许可、依赖与引用机制。
- upstream/：五个 MIT 上游固定 Git 子模块；另两项无明确许可，仅记录来源，不分发或默认安装。
- pipeline/：原创八阶段总控和生态证据/Zotero 验收规则；同步入口位于 .agents/skills/chinese-thesis-citation-pipeline。
- manage_skills.py：只读已固定的 Git 对象，核对 HEAD、SKILL.md blob、MIT notice，复制到新目录或生成 ZIP，附 SHA256 清单。不会安装 Python 依赖、调用 API 或运行第三方脚本。
- CHATGPT_PROJECT_SETUP.md：在新对话中复用的项目指令（非自动原生安装）。

## 在本机获取与管理
需要 Git、Python 3.9+。先 clone 仓库或更新已有 clone；只初始化本目录五个子模块，勿用 --remote（会脱离锁定版本）。

```sh
git clone https://github.com/amber822705-cmd/Zcunchu.git
cd Zcunchu
git submodule update --init -- citation-skills/upstream/agent-skills citation-skills/upstream/skill citation-skills/upstream/chinese-reference-formatter-skill citation-skills/upstream/bibtex-literature-review citation-skills/upstream/scipilot-cite-skill
python citation-skills/manage_skills.py list
python citation-skills/manage_skills.py install --output ./citation-bundle
python citation-skills/manage_skills.py package --output ./citation-bundle.zip
```

若仅需要自编总控，使用 --pipeline-only，无需初始化子模块。输出必须是不存在的路径；不会覆盖已有 Skills。install 生成可审查的 Skill 目录束，不自动注册到任何客户端；按客户端支持的导入方式选择所需目录。阅读上游许可和依赖后再决定是否运行脚本。默认不能获得无许可证两项的代码包，作者授权后可自行配置；Zotero 优先使用官方 Word 插件。ZIP 不包含私人 Zotero 库、API key 或论文数据。

## 核验范围
见 AUDIT.md。仅固定版本静态审阅，没有执行任何上游脚本、安装依赖、检索实际论文或连接 Zotero/Word。GitHub 仓库保存与本机/ChatGPT 安装是不同操作；本说明不保证某客户端支持所有功能。
