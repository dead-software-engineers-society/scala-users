import React from 'react';
import clsx from 'clsx';
import styles from './styles.module.css';



type SvgFeatureItem = {
  imgType: "svg";
  title: string;
  Svg: React.ComponentType<React.ComponentProps<'svg'>>;
  description: React.JSX.Element;
};

type PngFeatureItem = {
  imgType: "png";
  title: string;
  Png: React.ComponentType<ImageData>;
  description: React.JSX.Element;
};

type FeatureItem = SvgFeatureItem | PngFeatureItem


const FeatureList: FeatureItem[] = [
  {
    imgType: "png",
    title: 'Are you Scala dev?',
    Png: require('@site/static/img/scala-logo.png').default,
    description: (
      <>
        Are you a developer who uses Scala or wants to use Scala but hard to find a Scala job?
      </>
    ),
  },
  {
    imgType: "png",
    title: 'Companies',
    Png: require('@site/static/img/enterprise.png').default,
    description: (
      <>
        Would you like to figure out what companies use Scala?
      </>
    ),
  },
  {
    imgType: "png",
    title: 'Where',
    Png: require('@site/static/img/map.png').default,
    description: (
      <>
        The <code>Scala Users</code> website is to help you find companies and organizations using Scala.
      </>
    ),
  },
];

function Feature(featureItem: FeatureItem) {
  if (featureItem.imgType === "svg") {
    return FeatureSvg(featureItem);
  } else {
    return FeaturePng(featureItem);
  }
}

function FeatureSvg({title, Svg, description}: SvgFeatureItem) {
  return (
    <div className={clsx('col col--4')}>
      <div className="text--center">
        <Svg className={styles.featureSvg} role="img" />
      </div>
      <div className="text--center padding-horiz--md">
        <h3>{title}</h3>
        <p>{description}</p>
      </div>
    </div>
  );
}

function FeaturePng({title, Png, description}: PngFeatureItem) {
  return (
    <div className={clsx('col col--4')}>
      <div className="text--center">
        {/*<img src={Png} className={styles.featurePng} alt={title} />*/}
        <img src={Png} className={styles.featurePng} alt={title} />
      </div>
      <div className="text--center padding-horiz--md">
        <h3>{title}</h3>
        <p>{description}</p>
      </div>
    </div>
  );
}

export default function HomepageFeatures(): JSX.Element {
  return (
    <section className={styles.features}>
      <div className="container">
        <div className="row">
          {FeatureList.map((props, idx) => (
            <Feature key={idx} {...props} />
          ))}
        </div>
      </div>
    </section>
  );
}
