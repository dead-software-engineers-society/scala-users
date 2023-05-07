// @ts-check
// Note: type annotations allow type checking and IDEs autocompletion

const googleAnalyticsConfig = require(require.resolve('./google-analytics.config.json'));

const lightCodeTheme = require('prism-react-renderer/themes/nightOwlLight');
const darkCodeTheme = require('prism-react-renderer/themes/nightOwl');

const isEmptyObject = obj => {
  for (field in obj) return false;
  return true;
};

const hasGoogleAnalytics = !isEmptyObject(googleAnalyticsConfig);

const presetConfig = {
  docs: {
    sidebarPath: require.resolve('./sidebars.js'),
  },
  blog: {
    showReadingTime: true,
  },
  theme: {
    customCss: require.resolve('./src/css/custom.css'),
  },
  // googleAnalytics,
}
if (hasGoogleAnalytics) {
  presetConfig['googleAnalytics'] = googleAnalyticsConfig;
}

/** @type {import('@docusaurus/types').Config} */
const config = {
  title: 'Scala Users',
  tagline: 'List of companies using Scala',
  favicon: 'img/favicon.png',

  // Set the production url of your site here
  url: 'https://your-docusaurus-test-site.com',
  // Set the /<baseUrl>/ pathname under which your site is served
  // For GitHub pages deployment, it is often '/<projectName>/'
  baseUrl: '/',

  // GitHub pages deployment config.
  // If you aren't using GitHub pages, you don't need these.
  organizationName: 'facebook', // Usually your GitHub org/user name.
  projectName: 'docusaurus', // Usually your repo name.

  onBrokenLinks: 'throw',
  onBrokenMarkdownLinks: 'warn',

  // Even if you don't use internalization, you can use this field to set useful
  // metadata like html lang. For example, if your site is Chinese, you may want
  // to replace "en" with "zh-Hans".
  i18n: {
    defaultLocale: 'en',
    locales: ['en'],
  },

  presets: [
    [
      'classic',
      /** @type {import('@docusaurus/preset-classic').Options} */
      (presetConfig),
    ],
  ],

  themeConfig:
    /** @type {import('@docusaurus/preset-classic').ThemeConfig} */
    ({
      // Replace with your project's social card
      image: 'img/scala-users-social-card.jpg',
      navbar: {
        title: 'Scala Users',
        logo: {
          alt: 'Scala Users Logo',
          src: 'img/scala-users-logo-64x64.png',
        },
        items: [
          {
            type: 'docSidebar',
            sidebarId: 'listSidebar',
            position: 'left',
            label: 'List',
          },
          {to: '/blog', label: 'Blog', position: 'left'},
          // {
          //   href: 'https://github.com/dead-software-engineers-society/scala-users',
          //   label: 'GitHub',
          //   position: 'right',
          // },
        ],
      },
      footer: {
        style: 'dark',
        links: [
          {
            title: 'Docs',
            items: [
              {
                label: 'List',
                to: '/docs/',
              },
            ],
          },
          {
            title: 'Useful Sites',
            items: [
              {
                label: 'ScalaJobs',
                href: 'https://scalajobs.com/',
              },
            ],
          },
          {
            title: 'More',
            items: [
              {
                label: 'Blog',
                to: '/blog',
              },
            ],
          },
        ],
        copyright: `<a href="https://www.flaticon.com/free-icons/scala" title="scala icons">Scala icons created by Freepik - Flaticon</a> | 
                    <a href="https://www.flaticon.com/free-icons/work" title="work icons">Work icons created by geotatah - Flaticon</a> |
                    <a href="https://www.flaticon.com/free-icons/map" title="map icons">Map icons created by Freepik - Flaticon</a><br>
                    Copyright © ${new Date().getFullYear()} Dead Software Engineers Society. Built with Docusaurus.`,
      },
      prism: {
        theme: lightCodeTheme,
        darkTheme: darkCodeTheme,
      },
    }),
};

module.exports = config;