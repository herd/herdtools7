export type SiteLink = {
  text: string;
  href: string;
};

// Plain data shared by HTML generation and the site components.
export type SiteContent = {
  name: string;
  editionLabel: string;
  title: string;
  introduction: string;
  disclaimer: readonly string[];
  footer: string;
  links: {
    upstream: SiteLink;
  };
  assets: {
    favicon: string;
  };
};
