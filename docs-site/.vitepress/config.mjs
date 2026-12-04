import { defineConfig } from 'vitepress'

export default defineConfig({
  title: '星枢 Xisp',
  description: '仓颉嵌入式 Lisp 脚本语言',
  lang: 'zh-CN',
  base: '/xisp/',
  outDir: '../docs/dist',
  lastUpdated: true,
  themeConfig: {
    nav: [
      { text: '指南', link: '/guide/01-quickstart' },
      { text: 'API 参考', link: '/api/' },
      { text: '扩展模块', link: '/ext/' },
      { text: '集成', link: '/integration/embedding' },
      { text: '科学计算', link: 'https://ystyle.top/xisp-sci/' },
    ],
    sidebar: {
      '/guide/': [
        {
          text: '入门',
          items: [
            { text: '快速开始', link: '/guide/01-quickstart' },
            { text: '基础语法', link: '/guide/02-basics' },
            { text: '现代语法', link: '/guide/03-modern' },
          ],
        },
        {
          text: '进阶',
          items: [
            { text: '宏系统', link: '/guide/04-macros' },
            { text: '模块系统', link: '/guide/05-modules' },
            { text: 'Unicode 支持', link: '/guide/06-unicode' },
            { text: 'REPL 指南', link: '/guide/07-repl' },
            { text: 'Windows 使用与构建', link: '/guide/08-windows' },
          ],
        },
      ],
      '/api/': [
        {
          text: '内置函数',
          items: [
            { text: '概览', link: '/api/index' },
            { text: '算术与比较', link: '/api/arithmetic' },
            { text: '列表操作', link: '/api/list' },
            { text: '哈希映射', link: '/api/hashmap' },
            { text: '谓词', link: '/api/predicates' },
            { text: '逻辑', link: '/api/logic' },
            { text: '字符串', link: '/api/string' },
            { text: '流程控制', link: '/api/control' },
            { text: '并发', link: '/api/async' },
          ],
        },
      ],
      '/ext/': [
        {
          text: '扩展模块',
          items: [
            { text: '总览', link: '/ext/' },
            { text: 'JSON', link: '/ext/json' },
            { text: 'HTTP 客户端', link: '/ext/net' },
            { text: 'HTTP 服务端', link: '/ext/httpd' },
          ],
        },
      ],
      '/integration/': [
        {
          text: '集成',
          items: [
            { text: '嵌入解释器', link: '/integration/embedding' },
            { text: '模块与依赖', link: '/integration/modules' },
            { text: '选项系统', link: '/integration/options' },
            { text: '沙箱', link: '/integration/sandbox' },
            { text: '桥接', link: '/integration/bridge' },
          ],
        },
      ],
    },
    socialLinks: [
      { icon: 'github', link: 'https://github.com/ystyle/xisp' },
    ],
    footer: {
      message: 'MIT License',
    },
    search: {
      provider: 'local',
    },
  },
})
