# Word 引用模式及验收

1. 原文备份；记录 Word/Zotero 版本、插件是否可用、实际文档版本、学校 CSL 名称与版本。通过用户授权的同一主机本地 API 或受控连接器确认 item key、库类型与真实 URI；不要将 localhost 理解成云端可访问用户电脑。导出文件题录仅用于匹配，不等于已链接。
2. 首选官方 Word 插件 Add/Edit Citation 定位原句、选择真实条目，Add/Edit Bibliography 生成目录；由 Document Preferences 设置学校 CSL。多个引用使用同一引文簇，具体页码用插件定位字段。不要 Unlink Citations；不要将插件生成的字段拆成纯文本。
3. 如仅能处理 OOXML：有授权并审查后才试用上游脚本；使用最小测试副本，不修改正式论文。检查 ADDIN ZOTERO_ITEM CSL_CITATION 和 ADDIN ZOTERO_BIBL 域结构、对应条目 URI，以及文档未丢失原有结构。源脚本追加段落而非原位替换，个人库 URI 与 APA 缓存不适用于所有库/学校。仅识别域不等于插件验收。
4. 在真实 Word 中刷新、编辑一条引文、检查文末自动重排、切换再恢复样式、保存重开、定位对应文献；检查目录、字体、标点、分页、修订、图表与公式。无法执行则清楚说明，交付“待插入/待刷新”清单与副本而非成功结论。
5. 无 Zotero：默认稳定占位及文献导入清单；用户同意替代后，bibtex-literature-review 的 Word REF/书签与自动列表是非 Zotero 方案；direct-citation-assistant 是超链接书签重排（许可证未明确，需授权）；SciPilot Word 脚本仅纯文本编号。选择一种，不混用。LaTeX 使用 BibTeX/BibLaTeX 与 cite key，独立验收。
6. 对新增文献仅在明确授权后导入指定库/集合；先去重，不发送凭据或全文到公共仓库。验收记录注明元数据验证、证据验证、字段结构、真实插件操作各自状态。
