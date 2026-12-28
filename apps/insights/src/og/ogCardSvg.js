import {
  buildMacroMatrixCardSvg,
  buildMacroOgScheduleSvg,
  buildMacroRecapCardSvg,
} from '../macro/macroCardSvg.js';
import { buildMacroEventViewModel } from '../macro/viewModel.ts';
import { macroShareOptions } from '../macro/shareStories.ts';

export const OG_CARD_WIDTH = 1200;
export const OG_CARD_HEIGHT = 630;

const OFFICIAL_BADGE_PATHS = {
  iron: `<path d="M165.577 82.7887C165.577 128.512 128.512 165.577 82.7887 165.577C37.0658 165.577 0 128.512 0 82.7887C0 37.0658 37.0658 0 82.7887 0C128.512 0 165.577 37.0658 165.577 82.7887Z" fill="#250917"/>
<path d="M82.7887 50.2651L90.066 72.6593L113.613 72.6602L94.5636 86.5014L101.839 108.896L82.7887 95.0563L63.7384 108.896L71.0139 86.5014L51.9646 72.6602L75.5115 72.6593L82.7887 50.2651Z" fill="#F2CF71"/>
<path d="M93.3705 68.1105L127.611 68.1121L99.9108 88.2389L110.49 120.804L82.7887 100.679L55.0871 120.804L65.6664 88.2389L37.9663 68.1121L72.2067 68.1105L82.7887 35.5466L93.3705 68.1105ZM75.5115 72.6594L51.9646 72.6603L71.014 86.5015L63.7383 108.896L82.7887 95.0564L101.839 108.896L94.5635 86.5015L113.613 72.6603L90.066 72.6594L82.7887 50.2653L75.5115 72.6594Z" fill="#FFAB96"/>
<path d="M82.5613 64.8213L86.5191 77.0791L99.3253 77.0796L88.9652 84.6559L92.922 96.9141L82.5613 89.3386L72.2006 96.9141L76.1575 84.6559L65.7973 77.0796L78.6035 77.0791L82.5613 64.8213Z" fill="#FFAB96"/>
<path d="M86.5191 77.0791L99.3253 77.0796L88.9652 84.6558L92.9221 96.9141L82.5613 89.3386L72.2005 96.9141L76.1574 84.6558L65.7972 77.0796L78.6035 77.0791L82.5613 64.8213L86.5191 77.0791ZM80.2591 79.3536H72.76L78.8267 83.7902L76.5192 90.9386L82.5613 86.5211L88.6031 90.9386L86.2959 83.7902L92.3624 79.3536H84.8635L82.5613 72.2236L80.2591 79.3536Z" fill="#250917"/>`,

  bronze: `<path d="M165.577 82.7887C165.577 128.512 128.512 165.577 82.7887 165.577C37.0658 165.577 0 128.512 0 82.7887C0 37.0658 37.0658 0 82.7887 0C128.512 0 165.577 37.0658 165.577 82.7887Z" fill="#250917"/>
<path d="M82.9024 39.1201L93.4266 64.5605L120.721 60.9545L103.951 82.7889L120.721 104.623L93.4266 101.017L82.9024 126.458L72.3783 101.017L45.0842 104.623L61.8541 82.7889L45.0842 60.9545L72.3783 64.5605L82.9024 39.1201Z" fill="#F2CF71"/>
<path d="M96.2944 59.5924L131.026 55.004L109.686 82.7883L131.026 110.573L96.2944 105.984L82.9024 138.357L69.5103 105.984L34.7788 110.573L56.1183 82.7883L34.7788 55.004L69.5103 59.5924L82.9024 27.2197L96.2944 59.5924ZM72.3782 64.5599L45.0841 60.9539L61.8541 82.7883L45.0841 104.623L72.3782 101.017L82.9024 126.457L93.4267 101.017L120.721 104.623L103.951 82.7883L120.721 60.9539L93.4267 64.5599L82.9024 39.1195L72.3782 64.5599Z" fill="#FFAB96"/>
<path d="M82.9025 55.2681L89.5349 71.2346L106.736 68.9714L96.1673 82.6748L106.736 96.3781L89.5349 94.115L82.9025 110.081L76.27 94.115L59.0691 96.3781L69.6376 82.6748L59.0691 68.9714L76.27 71.2346L82.9025 55.2681Z" fill="#FF572D"/>
<path d="M89.5349 71.2345L106.736 68.9714L96.1674 82.6748L106.736 96.3781L89.5349 94.115L82.9025 110.081L76.27 94.115L59.0691 96.3781L69.6375 82.6748L59.0691 68.9714L76.27 71.2345L82.9025 55.2681L89.5349 71.2345ZM77.7017 73.717L64.2349 71.945L72.5099 82.6748L64.2347 93.4043L77.7017 91.6327L82.9025 104.152L88.1032 91.6327L101.57 93.4043L93.295 82.6748L101.57 71.945L88.1032 73.717L82.9025 61.1971L77.7017 73.717Z" fill="#250917"/>
<path d="M88.816 82.7885C88.816 86.0544 86.2193 88.702 83.0162 88.702C79.8131 88.702 77.2164 86.0544 77.2164 82.7885C77.2164 79.5226 79.8131 76.875 83.0162 76.875C86.2193 76.875 88.816 79.5226 88.816 82.7885Z" fill="#F2CF71"/>
<path d="M86.5415 82.7885C86.5415 80.7368 84.9218 79.1494 83.0162 79.1494C81.1106 79.1494 79.4908 80.7368 79.4908 82.7885C79.4908 84.8401 81.1106 86.4275 83.0162 86.4275V88.702C79.8131 88.702 77.2164 86.0544 77.2164 82.7885C77.2164 79.5226 79.8131 76.875 83.0162 76.875C86.2193 76.875 88.816 79.5226 88.816 82.7885C88.816 86.0544 86.2193 88.702 83.0162 88.702V86.4275C84.9218 86.4275 86.5415 84.8401 86.5415 82.7885Z" fill="#FFAB96"/>`,

  silver: `<path d="M165.577 82.7887C165.577 128.512 128.512 165.577 82.7887 165.577C37.0658 165.577 0 128.512 0 82.7887C0 37.0658 37.0658 0 82.7887 0C128.512 0 165.577 37.0658 165.577 82.7887Z" fill="#250917"/>
<path d="M82.9025 35.481L94.8774 58.0364L119.978 53.3357L109.81 76.7611L129.135 93.4548L104.481 100.11L103.478 125.628L82.9025 110.502L62.327 125.628L61.3244 100.11L36.6699 93.4548L55.9951 76.7611L45.8268 53.3357L70.9276 58.0364L82.9025 35.481Z" fill="#FFAB96"/>
<path d="M97.3268 52.9495L127.562 47.2875L115.314 75.5045L138.593 95.6135L108.894 103.631L107.687 134.368L82.9025 116.148L58.118 134.368L56.9104 103.63L27.2124 95.6135L50.4907 75.5045L38.2426 47.2875L68.4779 52.9495L82.9025 25.7803L97.3268 52.9495ZM70.9276 58.0363L45.8268 53.3356L55.9951 76.7612L36.6699 93.4548L61.3244 100.11L62.327 125.628L82.9025 110.502L103.478 125.628L104.481 100.11L129.135 93.4548L109.81 76.7612L119.978 53.3356L94.8773 58.0363L82.9025 35.481L70.9276 58.0363Z" fill="#FF572D"/>
<path d="M82.7887 57.0879L89.2787 69.3122L102.883 66.7645L97.3716 79.4603L107.845 88.5078L94.4833 92.1149L93.9399 105.944L82.7887 97.7467L71.6375 105.944L71.0942 92.1149L57.7322 88.5078L68.2058 79.4603L62.695 66.7645L76.2987 69.3122L82.7887 57.0879Z" fill="#F2CF71"/>
<path d="M89.2788 69.3122L102.882 66.7646L97.3716 79.4602L107.845 88.5077L94.4833 92.115L93.94 105.945L82.7887 97.7466L71.6374 105.945L71.0941 92.115L57.7322 88.5077L68.2058 79.4602L62.695 66.7646L76.2987 69.3122L82.7887 57.0879L89.2788 69.3122ZM77.5236 71.8556L66.4871 69.7886L70.958 80.0886L62.4609 87.4282L73.3013 90.3548L73.7419 101.574L82.7887 94.9238L91.8353 101.574L92.2762 90.3548L103.116 87.4282L94.6195 80.0886L99.0901 69.7886L88.0539 71.8556L82.7887 61.9381L77.5236 71.8556Z" fill="#250917"/>`,

  gold: `<path d="M165.577 82.7887C165.577 128.512 128.512 165.577 82.7888 165.577C37.0658 165.577 3.05176e-05 128.512 3.05176e-05 82.7887C3.05176e-05 37.0658 37.0658 0 82.7888 0C128.512 0 165.577 37.0658 165.577 82.7887Z" fill="#250917"/>
<path d="M82.9025 32.979L95.932 51.4464L118.204 47.6012L114.359 69.8729L132.826 82.9024L114.359 95.9319L118.204 118.204L95.932 114.358L82.9025 132.826L69.8729 114.358L47.6013 118.204L51.4464 95.9319L32.979 82.9024L51.4464 69.8729L47.6013 47.6012L69.8729 51.4464L82.9025 32.979Z" fill="#FFAB96"/>
<path d="M97.9911 46.4743L123.783 42.0217L119.33 67.8134L140.716 82.9023L119.33 97.991L123.783 123.783L97.9911 119.33L82.9025 140.716L67.8136 119.33L42.0219 123.783L46.4745 97.991L25.0886 82.9023L46.4745 67.8134L42.0219 42.0217L67.8136 46.4743L82.9025 25.0884L97.9911 46.4743ZM69.873 51.4463L47.6013 47.6011L51.4465 69.8728L32.9791 82.9023L51.4465 95.9318L47.6013 118.203L69.873 114.358L82.9025 132.826L95.9319 114.358L118.204 118.203L114.358 95.9318L132.826 82.9023L114.358 69.8728L118.204 47.6011L95.9319 51.4463L82.9025 32.9789L69.873 51.4463Z" fill="#FF572D"/>
<path d="M82.7887 46.1704L92.3457 59.716L108.682 56.8956L105.861 73.2315L119.407 82.7885L105.861 92.3455L108.682 108.681L92.3457 105.861L82.7887 119.407L73.2318 105.861L56.8958 108.681L59.7162 92.3455L46.1707 82.7885L59.7162 73.2315L56.8958 56.8956L73.2318 59.716L82.7887 46.1704Z" fill="#F2CF71"/>
<path d="M92.3457 59.7161L108.682 56.8957L105.861 73.2315L119.407 82.7885L105.861 92.3455L108.682 108.681L92.3457 105.861L82.7887 119.407L73.2318 105.861L56.8959 108.681L59.7163 92.3455L46.1707 82.7885L59.7163 73.2315L56.8959 56.8957L73.2318 59.7161L82.7887 46.1704L92.3457 59.7161ZM74.2615 62.2017L59.6854 59.6852L62.202 74.2612L50.1158 82.7885L62.202 91.3158L59.6854 105.892L74.2615 103.375L82.7887 115.461L91.316 103.375L105.892 105.892L103.376 91.3158L115.461 82.7885L103.376 74.2612L105.892 59.6852L91.316 62.2017L82.7887 50.1155L74.2615 62.2017Z" fill="#250917"/>
<path d="M82.9025 60.7271L88.6901 68.9301L98.583 67.2221L96.875 77.115L105.078 82.9026L96.875 88.6902L98.583 98.5831L88.6901 96.8751L82.9025 105.078L77.1149 96.8751L67.222 98.5831L68.93 88.6902L60.7269 82.9026L68.93 77.115L67.222 67.2221L77.1149 68.9301L82.9025 60.7271Z" fill="#FF572D"/>
<path d="M88.69 68.9301L98.5831 67.222L96.875 77.1151L105.078 82.9026L96.875 88.6901L98.5831 98.5832L88.69 96.8752L82.9025 105.078L77.1149 96.8752L67.2219 98.5832L68.9299 88.6901L60.7269 82.9026L68.9299 77.1151L67.2219 67.222L77.1149 68.9301L82.9025 60.7271L88.69 68.9301ZM78.1446 71.4159L70.0116 70.0117L71.4158 78.1448L64.6721 82.9026L71.4158 87.6604L70.0116 95.7933L78.1446 94.3893L82.9025 101.133L87.6603 94.3893L95.7931 95.7933L94.3892 87.6604L101.133 82.9026L94.3892 78.1448L95.7931 70.0117L87.6603 71.4159L82.9025 64.6722L78.1446 71.4159Z" fill="#FFAB96"/>
<path d="M89.612 82.9029C89.612 86.6085 86.608 89.6124 82.9025 89.6124C79.1969 89.6124 76.1929 86.6085 76.1929 82.9029C76.1929 79.1973 79.1969 76.1934 82.9025 76.1934C86.608 76.1934 89.612 79.1973 89.612 82.9029Z" fill="#250917"/>
<path d="M87.3376 82.9029C87.3376 80.4534 85.3519 78.4678 82.9025 78.4678C80.453 78.4678 78.4673 80.4534 78.4673 82.9029C78.4673 85.3523 80.453 87.338 82.9025 87.338V89.6124C79.1969 89.6124 76.1929 86.6085 76.1929 82.9029C76.1929 79.1973 79.1969 76.1934 82.9025 76.1934C86.608 76.1934 89.612 79.1973 89.612 82.9029C89.612 86.6085 86.608 89.6124 82.9025 89.6124V87.338C85.3519 87.338 87.3376 85.3523 87.3376 82.9029Z" fill="#F2CF71"/>`,

  platinum: `<path d="M165.577 82.7887C165.577 128.512 128.512 165.577 82.7887 165.577C37.0658 165.577 0 128.512 0 82.7887C0 37.0658 37.0658 0 82.7887 0C128.512 0 165.577 37.0658 165.577 82.7887Z" fill="#250917"/>
<path d="M82.9025 26.1558L98.0495 41.1726L119.305 39.4054L121.256 60.6452L138.675 72.9545L126.517 90.4791L131.948 111.105L111.37 116.715L102.272 136.006L82.9025 127.076L63.5328 136.006L54.4353 116.715L33.8569 111.105L39.2883 90.4791L27.1299 72.9545L44.5488 60.6452L46.4995 39.4054L67.7554 41.1726L82.9025 26.1558Z" fill="#FF572D"/>
<path d="M99.7624 36.4657L123.423 34.4987L125.594 58.1408L144.983 71.8424L131.449 91.3488L137.495 114.308L114.589 120.552L104.463 142.026L82.9024 132.085L61.3421 142.026L51.2154 120.552L28.3096 114.308L34.3552 91.3488L20.8218 71.8424L40.2107 58.1408L42.3821 34.4987L66.0422 36.4657L82.9024 19.7505L99.7624 36.4657ZM67.7554 41.1729L46.4996 39.4055L44.5488 60.6453L27.1299 72.9547L39.2883 90.4793L33.8568 111.105L54.4354 116.715L63.5328 136.006L82.9024 127.076L102.272 136.006L111.37 116.715L131.948 111.105L126.517 90.4793L138.675 72.9547L121.256 60.6453L119.305 39.4055L98.0495 41.1729L82.9024 26.1559L67.7554 41.1729Z" fill="#F2CF71"/>
<path d="M82.7888 44.1235L93.0997 54.376L107.569 53.1694L108.897 67.6706L120.754 76.0745L112.478 88.039L116.175 102.121L102.167 105.951L95.9741 119.122L82.7888 113.025L69.6034 119.122L63.4105 105.951L49.4023 102.121L53.0996 88.039L44.8231 76.0745L56.6806 67.6706L58.0084 53.1694L72.4778 54.376L82.7888 44.1235Z" fill="#FFAB96"/>
<path d="M93.0996 54.376L107.569 53.1694L108.897 67.6706L120.754 76.0744L112.478 88.0391L116.175 102.121L102.167 105.951L95.9741 119.122L82.7887 113.025L69.6033 119.122L63.4104 105.951L49.4024 102.121L53.0996 88.0391L44.8231 76.0744L56.6805 67.6706L58.0085 53.1694L72.4779 54.376L82.7887 44.1235L93.0996 54.376ZM73.3361 56.7299L60.0675 55.6233L58.8501 68.9207L47.9726 76.6297L55.565 87.6051L52.1739 100.521L65.0223 104.034L70.6999 116.109L82.7887 110.519L94.8773 116.109L100.555 104.034L113.403 100.521L110.012 87.6051L117.605 76.6297L106.727 68.9207L105.51 55.6233L92.2413 56.7299L82.7887 47.3308L73.3361 56.7299Z" fill="#250917"/>
<path d="M82.675 60.272L87.7308 75.7514L104.09 75.7521L90.8554 85.3195L95.91 100.799L82.675 91.2329L69.44 100.799L74.4946 85.3195L61.2603 75.7521L77.6192 75.7514L82.675 60.272Z" fill="#F2CF71"/>
<path d="M87.7307 75.7515L104.09 75.752L90.8554 85.3194L95.9099 100.799L82.675 91.2329L69.4401 100.799L74.4947 85.3194L61.2604 75.752L77.6193 75.7515L82.675 60.272L87.7307 75.7515ZM79.2692 78.0257L68.288 78.0262L77.1718 84.4483L73.771 94.8622L82.675 88.4265L91.5788 94.8622L88.1783 84.4483L97.0618 78.0262L86.0809 78.0257L82.675 67.5976L79.2692 78.0257Z" fill="#FF572D"/>`,

  diamond: `<path d="M165.577 82.7887C165.577 128.512 128.512 165.577 82.7887 165.577C37.0658 165.577 0 128.512 0 82.7887C0 37.0658 37.0658 0 82.7887 0C128.512 0 165.577 37.0658 165.577 82.7887Z" fill="#250917"/>
<path d="M82.9025 8.64307L99.8543 19.6375L120.032 18.592L129.216 36.5893L147.213 45.7729L146.168 65.9509L157.162 82.9027L146.168 99.8546L147.213 120.033L129.216 129.216L120.032 147.214L99.8543 146.168L82.9025 157.162L65.9506 146.168L45.7726 147.214L36.5891 129.216L18.5917 120.033L19.6372 99.8546L8.64279 82.9027L19.6372 65.9509L18.5917 45.7729L36.5891 36.5893L45.7726 18.592L65.9506 19.6375L82.9025 8.64307Z" fill="#FF572D"/>
<path d="M101.092 15.0177L122.743 13.896L132.597 33.2072L151.909 43.0614L150.787 64.7123L162.584 82.9021L150.787 101.092L151.909 122.743L132.597 132.597L122.743 151.908L101.092 150.786L82.9025 162.584L64.7127 150.786L43.0618 151.908L33.2076 132.597L13.8964 122.743L15.018 101.092L3.22107 82.9021L15.018 64.7123L13.8964 43.0614L33.2076 33.2072L43.0618 13.896L64.7127 15.0177L82.9025 3.2207L101.092 15.0177ZM65.9505 19.6369L45.7726 18.5914L36.589 36.5886L18.5918 45.7723L19.6373 65.9502L8.6428 82.9021L19.6373 99.8541L18.5918 120.032L36.589 129.216L45.7726 147.213L65.9505 146.167L82.9025 157.162L99.8544 146.167L120.032 147.213L129.216 129.216L147.213 120.032L146.168 99.8541L157.162 82.9021L146.168 65.9502L147.213 45.7723L129.216 36.5886L120.032 18.5914L99.8544 19.6369L82.9025 8.64243L65.9505 19.6369Z" fill="#F2CF71"/>
<path d="M82.9025 25.7007L96.0123 34.1696L111.617 33.3642L118.719 47.2274L132.637 54.3015L131.829 69.8444L140.331 82.9022L131.829 95.9601L132.637 111.503L118.719 118.577L111.617 132.44L96.0123 131.635L82.9025 140.104L69.7927 131.635L54.188 132.44L47.0858 118.577L33.1675 111.503L33.976 95.9601L25.4735 82.9022L33.976 69.8444L33.1675 54.3015L47.0858 47.2274L54.188 33.3642L69.7927 34.1696L82.9025 25.7007Z" fill="#FFAB96"/>
<path d="M96.0124 34.1696L111.617 33.3642L118.719 47.2275L132.638 54.3015L131.829 69.8443L140.331 82.9022L131.829 95.9601L132.638 111.503L118.719 118.577L111.617 132.44L96.0124 131.635L82.9025 140.104L69.7926 131.635L54.188 132.44L47.0858 118.577L33.1674 111.503L33.9761 95.9601L25.4735 82.9022L33.9761 69.8443L33.1674 54.3015L47.0858 47.2275L54.188 33.3642L69.7926 34.1696L82.9025 25.7007L96.0124 34.1696ZM70.4094 36.4788L55.5409 35.7114L48.7738 48.9208L35.5156 55.6592L36.2858 70.4654L28.1875 82.9022L36.2858 95.3391L35.5156 110.145L48.7738 116.884L55.5409 130.093L70.4094 129.326L82.9025 137.396L95.3956 129.326L110.264 130.093L117.031 116.884L130.289 110.145L129.519 95.3391L137.617 82.9022L129.519 70.4654L130.289 55.6592L117.031 48.9208L110.264 35.7114L95.3956 36.4788L82.9025 28.4082L70.4094 36.4788Z" fill="#250917"/>
<path d="M82.7887 47.5352L92.3351 53.2169L103.376 54.268L107.782 64.5123L116.1 71.8947L113.682 82.7886L116.1 93.6825L107.782 101.065L103.376 111.309L92.3351 112.36L82.7887 118.042L73.2423 112.36L62.2009 111.309L57.7958 101.065L49.477 93.6825L51.8958 82.7886L49.477 71.8947L57.7958 64.5123L62.2009 54.268L73.2423 53.2169L82.7887 47.5352Z" fill="#F2CF71"/>
<path d="M92.3353 53.217L103.376 54.268L107.782 64.5122L116.1 71.8947L113.682 82.7886L116.1 93.6825L107.782 101.065L103.376 111.309L92.3353 112.36L82.7887 118.042L73.2422 112.36L62.2011 111.309L57.7959 101.065L49.477 93.6825L51.8958 82.7886L49.477 71.8947L57.7959 64.5122L62.2011 54.268L73.2422 53.217L82.7887 47.5352L92.3353 53.217ZM73.9665 55.4328L63.7581 56.4045L59.685 65.8766L51.9873 72.7076L54.2255 82.7886L51.9873 92.8693L59.685 99.7006L63.7581 109.172L73.9665 110.144L82.7887 115.395L91.611 110.144L101.819 109.172L105.893 99.7006L113.59 92.8693L111.352 82.7886L113.59 72.7076L105.893 65.8766L101.819 56.4045L91.611 55.4328L82.7887 50.1816L73.9665 55.4328Z" fill="#FF572D"/>
<path d="M82.7887 60.0444L87.1763 75.3404L102.683 71.4734L91.5639 82.9023L102.683 94.3313L87.1763 90.4642L82.7887 105.76L78.4011 90.4642L62.8947 94.3313L74.0136 82.9023L62.8947 71.4734L78.4011 75.3404L82.7887 60.0444Z" fill="#FFAB96"/>
<path d="M87.1763 75.3403L102.683 71.4734L91.5639 82.9023L102.683 94.3313L87.1763 90.4643L82.7887 105.76L78.4012 90.4643L62.8947 94.3313L74.0136 82.9023L62.8947 71.4734L78.4012 75.3403L82.7887 60.0444L87.1763 75.3403ZM79.9819 78.0787L70.0955 75.6131L77.1867 82.9023L70.0955 90.1913L79.9819 87.7259L82.7887 97.5114L85.5956 87.7259L95.4817 90.1913L88.3908 82.9023L95.4817 75.6131L85.5956 78.0787L82.7887 68.293L79.9819 78.0787Z" fill="#250917"/>`,
};

const TIER_COLORS = {
  iron: { primary: '#FFAB96', secondary: '#F2CF71', glow: '#FFAB96' },
  bronze: { primary: '#F2CF71', secondary: '#FF572D', glow: '#FFAB96' },
  silver: { primary: '#FFAB96', secondary: '#FF572D', glow: '#FF572D' },
  gold: { primary: '#F2CF71', secondary: '#FF572D', glow: '#F2CF71' },
  platinum: { primary: '#F2CF71', secondary: '#FF572D', glow: '#FF572D' },
  diamond: { primary: '#F2CF71', secondary: '#FF572D', glow: '#FF572D' },
};

const DEFAULT_TIER_PALETTE = { primary: '#FFAB96', secondary: '#FF572D', glow: '#FF572D' };
const SANS_FONT = 'Uncut Sans, sans-serif';
const MONO_FONT = 'JetBrains Mono, Uncut Sans, monospace';

export function escapeXml(value) {
  return String(value ?? '')
    .replaceAll('&', '&amp;')
    .replaceAll('<', '&lt;')
    .replaceAll('>', '&gt;')
    .replaceAll('"', '&quot;')
    .replaceAll("'", '&apos;');
}

export function shortAddress(address) {
  if (typeof address !== 'string' || address.length < 12) return String(address ?? '');
  return `${address.slice(0, 6)}...${address.slice(-4)}`;
}

function resolveTierPalette(tier) {
  if (!tier) return DEFAULT_TIER_PALETTE;
  return TIER_COLORS[String(tier).trim().toLowerCase()] ?? DEFAULT_TIER_PALETTE;
}

function getOfficialBadgePaths(tier) {
  if (!tier) return null;
  const key = String(tier).trim().toLowerCase();
  return Object.prototype.hasOwnProperty.call(OFFICIAL_BADGE_PATHS, key)
    ? OFFICIAL_BADGE_PATHS[key]
    : null;
}

export function formatUsdgAssets(raw) {
  if (typeof raw !== 'string' || !/^-?\d+$/.test(raw)) return 'Unavailable';
  const value = BigInt(raw);
  const neg = value < 0n;
  const abs = neg ? -value : value;
  // Match formatAssets in the browser, including rounding up to the next whole USDG.
  const cents = (abs + 5_000n) / 10_000n;
  const whole = cents / 100n;
  const frac = (cents % 100n).toString().padStart(2, '0');
  const formattedWhole = whole.toString().replace(/\B(?=(\d{3})+(?!\d))/g, ',');
  return `${neg ? '−' : ''}${formattedWhole}.${frac} USDG`;
}

export function formatCompactUsdg(raw) {
  if (typeof raw !== 'string' || !/^-?\d+$/.test(raw)) return 'Unavailable';
  const num = Number(BigInt(raw)) / 1e6;
  if (!Number.isFinite(num)) return 'Unavailable';
  const abs = Math.abs(num);
  const sign = num < 0 ? '−' : '';
  if (abs >= 1e9) return `${sign}${(abs / 1e9).toFixed(2)}B USDG`;
  if (abs >= 1e6) return `${sign}${(abs / 1e6).toFixed(2)}M USDG`;
  if (abs >= 1e3) return `${sign}${(abs / 1e3).toFixed(2)}K USDG`;
  return `${sign}${abs.toFixed(2)} USDG`;
}

export function formatSignedUsdg(raw) {
  if (typeof raw !== 'string' || !/^-?\d+$/.test(raw)) {
    return { text: 'Unavailable', tone: 'neutral' };
  }
  const value = BigInt(raw);
  if (value > 0n) return { text: `+${formatUsdgAssets(value.toString())}`, tone: 'positive' };
  if (value < 0n) return { text: `−${formatUsdgAssets((-value).toString())}`, tone: 'negative' };
  return { text: formatUsdgAssets('0'), tone: 'neutral' };
}

function formatPrice18(raw) {
  if (typeof raw !== 'string') return '—';
  const trimmed = raw.trim();
  if (/^\d+$/.test(trimmed)) {
    const units = BigInt(trimmed);
    if (units > 0n && units < 200_000_000n) {
      return (Number(200_000_000n - units) / 1e8).toLocaleString('en-US', {
        minimumFractionDigits: 4, maximumFractionDigits: 5,
      });
    }
    const num = Number(units) / 1e18;
    return Number.isFinite(num) ? num.toFixed(4) : '—';
  }
  const parsed = Number(trimmed);
  return Number.isFinite(parsed) ? parsed.toFixed(4) : '—';
}

function formatPlxyQty(raw) {
  if (typeof raw !== 'string' || !/^-?\d+$/.test(raw)) return '—';
  const num = Math.abs(Number(BigInt(raw))) / 1e18;
  if (!Number.isFinite(num)) return '—';
  return `${num.toFixed(num >= 100 ? 1 : 2)} PLXY`;
}

function formatUtcShort(iso) {
  if (!iso) return '—';
  const date = new Date(iso);
  if (Number.isNaN(date.getTime())) return '—';
  const months = ['Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', 'Jul', 'Aug', 'Sep', 'Oct', 'Nov', 'Dec'];
  const day = String(date.getUTCDate()).padStart(2, '0');
  const mon = months[date.getUTCMonth()];
  const year = String(date.getUTCFullYear());
  const hh = String(date.getUTCHours()).padStart(2, '0');
  const mm = String(date.getUTCMinutes()).padStart(2, '0');
  return `${day} ${mon} ${year}, ${hh}:${mm}`;
}

function computeRoePercent(pnlRaw, baseRaw) {
  if (typeof pnlRaw !== 'string' || typeof baseRaw !== 'string') return null;
  if (!/^-?\d+$/.test(pnlRaw) || !/^\d+$/.test(baseRaw)) return null;
  const base = BigInt(baseRaw);
  if (base <= 0n) return null;
  const pct = (Number(BigInt(pnlRaw)) / Number(base)) * 100;
  if (!Number.isFinite(pct)) return null;
  return `${pct >= 0 ? '+' : ''}${pct.toFixed(2)}%`;
}

function toneHex(tone) {
  if (tone === 'positive') return '#00ff99';
  if (tone === 'negative') return '#ff572d';
  return '#fff5f9';
}

function networkLabelForChain(chainId) {
  if (chainId === 42161) return 'Arbitrum One';
  if (chainId === 421614) return 'Arbitrum Sepolia';
  return chainId ? `Chain ${String(chainId)}` : 'Arbitrum';
}

function renderPletherLogo(x, y, scale) {
  return `<g transform="translate(${String(x)}, ${String(y)}) scale(${scale.toFixed(4)})">
    <path d="M178.41 206.91C194.343 206.91 207.26 193.993 207.26 178.06C207.26 162.127 194.343 149.21 178.41 149.21C162.477 149.21 149.56 162.127 149.56 178.06C149.56 193.993 162.477 206.91 178.41 206.91Z" fill="#FFF5F9"/>
    <path d="M65.13 72.82H0.27V137.64H65.13V72.82Z" fill="#FFF5F9"/>
    <path d="M65.4 145.64H0V210.47H65.4V145.64Z" fill="#FFF5F9"/>
    <path d="M137.99 145.64H73.13V210.47H137.99V145.64Z" fill="#FFF5F9"/>
    <path d="M137.98 0H73.13V64.82H137.98V0Z" fill="#FFF5F9"/>
    <path d="M65.13 0H0.28V64.82H65.13V0Z" fill="#FFF5F9"/>
    <path d="M210.84 0H145.98V64.82H210.84V0Z" fill="#FFF5F9"/>
    <path d="M210.84 72.82H145.98V137.64H210.84V72.82Z" fill="#FFF5F9"/>
    <path d="M73.13 72.82V137.64H137.99V72.82H73.13ZM105.56 134.08C89.63 134.08 76.71 121.17 76.71 105.23C76.71 89.29 89.63 76.39 105.56 76.39C121.49 76.39 134.41 89.3 134.41 105.23C134.41 121.16 121.49 134.08 105.56 134.08Z" fill="#FFF5F9"/>
  </g>`;
}

function renderPletherLogotype(x, y, scale) {
  return `<g transform="translate(${String(x)}, ${String(y)}) scale(${scale.toFixed(4)})">
    <path d="M48.96 36.67C48.96 52.97 39.3 58.7 27.9 58.7C20.28 58.7 14.16 56.24 10.32 51.38V76.09H0V15.29H10.32V21.88C14.16 17.1 20.28 14.56 27.9 14.56C39.3 14.56 48.96 20.36 48.96 36.66V36.67ZM38.7 36.67C38.7 28.19 33.66 24.93 24.48 24.93C15.3 24.93 10.32 28.19 10.32 36.67C10.32 45.15 15.3 48.34 24.48 48.34C33.66 48.34 38.7 45.08 38.7 36.67Z" fill="#FFF5F9"/>
    <path d="M63.42 0V57.97H53.16V0H63.42Z" fill="#FFF5F9"/>
    <path d="M105.18 42.68H115.38C113.04 53.55 104.28 58.69 91.2 58.69C78.12 58.69 67.32 52.31 67.32 36.66C67.32 21.01 77.46 14.56 91.8 14.56C105.24 14.56 115.98 20.14 115.98 39.56H77.82C78.96 46.37 84.36 48.62 91.2 48.62C98.04 48.62 102.6 47.03 105.18 42.68ZM78.19 31.67H105.01C103.27 25.66 98.23 23.99 91.75 23.99C84.73 23.99 79.81 25.66 78.19 31.67Z" fill="#FFF5F9"/>
    <path d="M136.33 25.65V37.97C136.33 46.23 137.65 48.33 143.89 48.33C147.13 48.33 148.93 48.33 153.07 47.61V57.61C149.65 58.33 145.75 58.7 141.01 58.7C131.89 58.7 126.01 54.57 126.01 45.15V25.66H116.71V15.3H123.37C124.83 15.3 126.01 14.12 126.01 12.66V2.91003H136.33V15.3H153.07V25.66H136.33V25.65Z" fill="#FFF5F9"/>
    <path d="M206.47 34.35L206.35 57.97H196.03V39.06C196.03 30 193.51 25.29 185.05 25.29C178.15 25.29 170.71 29.57 167.53 34.06V57.97H157.27V0H167.53V22.75C172.57 17.97 179.53 14.56 188.11 14.56C197.53 14.56 206.35 18.62 206.47 34.34V34.35Z" fill="#FFF5F9"/>
    <path d="M247.88 42.68H258.08C255.74 53.55 246.98 58.69 233.9 58.69C220.82 58.69 210.02 52.31 210.02 36.66C210.02 21.01 220.16 14.56 234.5 14.56C247.94 14.56 258.68 20.14 258.68 39.56H220.52C221.66 46.37 227.06 48.62 233.9 48.62C240.74 48.62 245.3 47.03 247.88 42.68ZM220.88 31.67H247.7C245.96 25.66 240.92 23.99 234.44 23.99C227.42 23.99 222.5 25.66 220.88 31.67Z" fill="#FFF5F9"/>
    <path d="M296.5 17.02V27.38C293.14 26.37 290.44 25.93 287.44 25.93C283.92 25.93 279.08 26.52 272.84 32.39V57.97H262.58V15.29H272.84V22.54C278.12 16.82 282.24 15.57 286.96 15.57C291.16 15.57 294.1 16.29 296.5 17.02Z" fill="#FFF5F9"/>
  </g>`;
}

function renderInsightsLogotype(x, y, scale) {
  return `<g transform="translate(${String(x)}, ${String(y)}) scale(${scale.toFixed(4)})">
    <path d="M0 15.29H5.15V57.97H0V15.29ZM0 0H5.15V5.5H0V0Z" fill="#FFAB96"/>
    <path d="M57.75 33.8V57.97H52.6V34.6C52.6 23.4 47.55 19.6 36.75 19.6C27.35 19.6 20.15 23.6 16.5 29.5V57.97H11.35V15.29H16.5V22.9C21.15 17.5 28.25 14.56 37.55 14.56C49.55 14.56 57.75 19.6 57.75 33.8Z" fill="#FFAB96"/>
    <path d="M62.15 44.6H67.4C68.35 50.6 74.25 53.75 84.55 53.75C94.95 53.75 101.35 51 101.35 45.8C101.35 41.2 97.55 39.6 83.95 38.4C69.15 37.1 63.45 33.7 63.45 26.4C63.45 18.6 71.45 14.56 84.05 14.56C96.35 14.56 104.25 18.4 105.45 26.6H100.2C99.15 21.3 93.45 19.5 84.05 19.5C74.45 19.5 68.7 21.8 68.7 26.1C68.7 30.4 72.65 32 86.05 33.2C100.95 34.5 106.65 37.9 106.65 45.6C106.65 54 98.55 58.7 84.55 58.7C71.15 58.7 63.15 54 62.15 44.6Z" fill="#FFAB96"/>
    <path d="M111.85 15.29H117V57.97H111.85V15.29ZM111.85 0H117V5.5H111.85V0Z" fill="#FFAB96"/>
    <path d="M163.35 15.29H168.5V55.2C168.5 70.6 159.8 76.7 145.4 76.7C132.5 76.7 124.8 72.1 123.4 63.4H128.65C129.9 69.2 135.6 71.8 145.4 71.8C156.8 71.8 163.35 67.6 163.35 55.6V48.8C159.4 55.2 152.4 58.7 143.6 58.7C131.6 58.7 122 52.6 122 36.66C122 20.7 131.6 14.56 143.6 14.56C152.4 14.56 159.4 18 163.35 24.4V15.29ZM127.25 36.66C127.25 48.8 134.1 53.75 144.8 53.75C155.6 53.75 163.35 48.8 163.35 36.66C163.35 24.5 155.6 19.55 144.8 19.55C134.1 19.55 127.25 24.5 127.25 36.66Z" fill="#FFAB96"/>
    <path d="M221.1 33.8V57.97H215.95V34.6C215.95 23.4 210.9 19.6 200.1 19.6C190.7 19.6 183.5 23.6 179.85 29.5V57.97H174.7V0H179.85V22.9C184.5 17.5 191.6 14.56 200.9 14.56C212.9 14.56 221.1 19.6 221.1 33.8Z" fill="#FFAB96"/>
    <path d="M237.75 20.3V42.4C237.75 51.2 240.2 53.75 247.7 53.75C251.1 53.75 253.7 53.6 256.9 52.9V57.8C253.6 58.4 250.4 58.7 246.7 58.7C236.9 58.7 232.6 54.4 232.6 43.4V20.3H223.3V15.29H230.4C231.61 15.29 232.6 14.3 232.6 13.09V2.91H237.75V15.29H256.9V20.3H237.75Z" fill="#FFAB96"/>
    <path d="M259.5 44.6H264.75C265.7 50.6 271.6 53.75 281.9 53.75C292.3 53.75 298.7 51 298.7 45.8C298.7 41.2 294.9 39.6 281.3 38.4C266.5 37.1 260.8 33.7 260.8 26.4C260.8 18.6 268.8 14.56 281.4 14.56C293.7 14.56 301.6 18.4 302.8 26.6H297.55C296.5 21.3 290.8 19.5 281.4 19.5C271.8 19.5 266.05 21.8 266.05 26.1C266.05 30.4 270 32 283.4 33.2C298.3 34.5 304 37.9 304 45.6C304 54 295.9 58.7 281.9 58.7C268.5 58.7 260.5 54 259.5 44.6Z" fill="#FFAB96"/>
  </g>`;
}

function renderBrandLockup() {
  return `<g>
    ${renderPletherLogo(60, 48, 0.21)}
    ${renderPletherLogotype(120, 56, 0.41)}
    <line x1="258" y1="53" x2="258" y2="88" stroke="#ffab96" stroke-opacity="0.35" stroke-width="1.5" />
    ${renderInsightsLogotype(274, 56, 0.41)}
  </g>`;
}

function pillWidth(label) {
  return Math.round(Math.max(104, label.length * 10.6 + 34));
}

function renderPill(x, y, label, bg, border, fg) {
  const width = pillWidth(label);
  return `<g>
    <rect x="${String(x)}" y="${String(y)}" width="${String(width)}" height="34" fill="${bg}" stroke="${border}" stroke-width="1.2" />
    <text x="${String(Math.round(x + width / 2))}" y="${String(y + 22)}" text-anchor="middle" fill="${fg}" font-family="${MONO_FONT}" font-size="14" font-weight="700" letter-spacing="1.2">${escapeXml(label)}</text>
  </g>`;
}

function fitStatFontSize(value, colW, maxSize) {
  const usableW = Math.max(80, colW - 48);
  const charCount = Math.max(1, String(value).length);
  const fitted = Math.floor(usableW / (charCount * 0.64));
  return Math.min(maxSize, Math.max(14, fitted));
}

function renderMetricRibbon(items, y) {
  const totalW = 1080;
  const height = 96;
  const count = items.length;
  const colW = totalW / count;

  const colsSvg = items
    .map((item, idx) => {
      const x = Math.round(60 + idx * colW);
      const width = Math.round(colW);
      const divider =
        idx > 0
          ? `<line x1="${String(x)}" y1="${String(y + 18)}" x2="${String(x)}" y2="${String(y + height - 18)}" stroke="#ffab96" stroke-opacity="0.2" stroke-width="1" />`
          : '';
      const labelSvg = `<text x="${String(x + 24)}" y="${String(y + 30)}" fill="#aa98a0" font-family="${SANS_FONT}" font-size="12" font-weight="700" letter-spacing="1.2">${escapeXml(item.label.toUpperCase())}</text>`;

      if (item.renderVisual) {
        return `<g>${divider}${labelSvg}${item.renderVisual(x + 24, y + 44, width - 48)}</g>`;
      }

      const fontSize = fitStatFontSize(item.value, width - (item.dotColor ? 24 : 0), 22);
      const valueX = item.dotColor ? x + 44 : x + 24;
      const dotSvg = item.dotColor
        ? `<circle cx="${String(x + 29)}" cy="${String(y + 60)}" r="4.5" fill="${item.dotColor}" />`
        : '';
      return `<g>
        ${divider}
        ${labelSvg}
        ${dotSvg}
        <text x="${String(valueX)}" y="${String(y + 68)}" fill="${item.accent ?? '#fff5f9'}" font-family="${MONO_FONT}" font-size="${String(fontSize)}" font-weight="700">${escapeXml(item.value)}</text>
      </g>`;
    })
    .join('');

  return `<g>
    <rect x="60" y="${String(y)}" width="${String(totalW)}" height="${String(height)}" fill="#3b212d" fill-opacity="0.36" />
    <line x1="60" y1="${String(y)}" x2="1140" y2="${String(y)}" stroke="#ffab96" stroke-opacity="0.28" stroke-width="1" />
    <line x1="60" y1="${String(y + height)}" x2="1140" y2="${String(y + height)}" stroke="#ffab96" stroke-opacity="0.16" stroke-width="1" />
    ${colsSvg}
  </g>`;
}

function renderFxSessionPips(activeDays, activeColor) {
  const clamped = Math.max(0, Math.min(5, Math.round(Number(activeDays) || 0)));
  const labels = ['M', 'T', 'W', 'T', 'F'];
  return (x, y) => {
    const pipW = 24;
    const pipH = 22;
    const gap = 6;
    const pips = labels
      .map((day, idx) => {
        const px = x + idx * (pipW + gap);
        const active = idx < clamped;
        return `<g>
          <rect x="${String(px)}" y="${String(y + 4)}" width="${String(pipW)}" height="${String(pipH)}" fill="${active ? activeColor : '#250917'}" fill-opacity="${active ? '0.2' : '0.6'}" stroke="${active ? activeColor : '#ffab96'}" stroke-opacity="${active ? '0.85' : '0.24'}" stroke-width="1.2" />
          <text x="${String(px + pipW / 2)}" y="${String(y + 19)}" text-anchor="middle" fill="${active ? activeColor : '#aa98a0'}" font-family="${MONO_FONT}" font-size="11" font-weight="700">${day}</text>
        </g>`;
      })
      .join('');
    const textX = x + 5 * (pipW + gap) + 10;
    return `${pips}<text x="${String(textX)}" y="${String(y + 21)}" fill="#fff5f9" font-family="${MONO_FONT}" font-size="20" font-weight="700">${String(clamped)} / 5</text>`;
  };
}

function renderExcursionMicroBar(mfeRaw, maeRaw, mfeText, maeText) {
  const mfeMag = typeof mfeRaw === 'string' && /^-?\d+$/.test(mfeRaw) ? Math.abs(Number(BigInt(mfeRaw))) : 0;
  const maeMag = typeof maeRaw === 'string' && /^-?\d+$/.test(maeRaw) ? Math.abs(Number(BigInt(maeRaw))) : 0;
  const total = mfeMag + maeMag;
  const mfeRatio = total > 0 ? Math.max(0.08, Math.min(0.92, mfeMag / total)) : 0.5;
  return (x, y, w) => {
    const barW = Math.max(80, w);
    const greenW = Math.round(barW * mfeRatio);
    const orangeW = Math.max(0, barW - greenW);
    const combined = `${mfeText} / ${maeText}`;
    const fontSize = fitStatFontSize(combined, w + 48, 17);
    return `
      <text x="${String(x)}" y="${String(y + 16)}" fill="#fff5f9" font-family="${MONO_FONT}" font-size="${String(fontSize)}" font-weight="700">${escapeXml(combined)}</text>
      <rect x="${String(x)}" y="${String(y + 27)}" width="${String(barW)}" height="6" fill="#250917" stroke="#ffab96" stroke-opacity="0.22" stroke-width="0.8" />
      <rect x="${String(x)}" y="${String(y + 27)}" width="${String(greenW)}" height="6" fill="#00ff99" fill-opacity="0.85" />
      <rect x="${String(x + greenW)}" y="${String(y + 27)}" width="${String(orangeW)}" height="6" fill="#ff572d" fill-opacity="0.85" />
    `;
  };
}

const PLXY_DISPLAY_CAP = 200_000_000n;

function parseOracleDisplayPrice(raw) {
  if (raw == null) return null;
  const trimmed = String(raw).trim();
  if (/^\d+$/.test(trimmed)) {
    const units = BigInt(trimmed);
    if (units > 0n && units < PLXY_DISPLAY_CAP) {
      return Number(PLXY_DISPLAY_CAP - units) / 1e8;
    }
    return null;
  }
  const parsed = Number(trimmed);
  if (Number.isFinite(parsed) && parsed > 0 && parsed < 2) {
    return parsed;
  }
  return null;
}

function parseOracleTimestampSec(value) {
  if (value == null) return null;
  if (typeof value === 'number') {
    if (!Number.isFinite(value) || value <= 0) return null;
    return value > 1e11 ? Math.floor(value / 1000) : Math.floor(value);
  }
  const trimmed = String(value).trim();
  if (!trimmed) return null;
  if (/^\d+$/.test(trimmed)) {
    const num = Number(trimmed);
    if (!Number.isFinite(num) || num <= 0) return null;
    return num > 1e11 ? Math.floor(num / 1000) : Math.floor(num);
  }
  const ms = Date.parse(trimmed);
  if (Number.isNaN(ms) || ms <= 0) return null;
  return Math.floor(ms / 1000);
}

function downsampleSeries(points, maxPoints) {
  if (points.length <= maxPoints || maxPoints < 2) return points;
  const out = [];
  const lastIdx = points.length - 1;
  for (let i = 0; i < maxPoints; i += 1) {
    const idx = i === maxPoints - 1 ? lastIdx : Math.round((i * lastIdx) / (maxPoints - 1));
    out.push(points[idx]);
  }
  return out;
}

function buildSmoothCurvePath(coords) {
  if (coords.length === 0) return '';
  if (coords.length === 1) return `M${coords[0].x.toFixed(1)},${coords[0].y.toFixed(1)}`;
  if (coords.length === 2) {
    return `M${coords[0].x.toFixed(1)},${coords[0].y.toFixed(1)} L${coords[1].x.toFixed(1)},${coords[1].y.toFixed(1)}`;
  }

  const n = coords.length;
  const slopes = [];
  for (let i = 0; i < n - 1; i += 1) {
    const dx = coords[i + 1].x - coords[i].x;
    slopes.push(dx > 0 ? (coords[i + 1].y - coords[i].y) / dx : 0);
  }

  const tangents = new Array(n).fill(0);
  tangents[0] = slopes[0];
  tangents[n - 1] = slopes[n - 2];
  for (let i = 1; i < n - 1; i += 1) {
    const prev = slopes[i - 1];
    const next = slopes[i];
    if (prev * next <= 0) {
      tangents[i] = 0;
    } else {
      const avg = (prev + next) / 2;
      const limit = 3 * Math.min(Math.abs(prev), Math.abs(next));
      tangents[i] = Math.sign(avg) * Math.min(Math.abs(avg), limit);
    }
  }

  const parts = [`M${coords[0].x.toFixed(1)},${coords[0].y.toFixed(1)}`];
  for (let i = 0; i < n - 1; i += 1) {
    const p0 = coords[i];
    const p1 = coords[i + 1];
    const dx = p1.x - p0.x;
    const cp1x = p0.x + dx / 3;
    const cp1y = p0.y + (tangents[i] * dx) / 3;
    const cp2x = p1.x - dx / 3;
    const cp2y = p1.y - (tangents[i + 1] * dx) / 3;
    parts.push(
      `C${cp1x.toFixed(1)},${cp1y.toFixed(1)} ${cp2x.toFixed(1)},${cp2y.toFixed(1)} ${p1.x.toFixed(1)},${p1.y.toFixed(1)}`,
    );
  }
  return parts.join(' ');
}

function renderOracle24hChart(priceHistory24h, currentBasketPrice, observedAt, accentOverride) {
  const plotX = 600;
  const plotY = 180;
  const plotW = 540;
  const plotH = 172;

  const byTimestamp = new Map();
  if (Array.isArray(priceHistory24h)) {
    for (const pt of priceHistory24h) {
      const ts = parseOracleTimestampSec(pt?.timestamp);
      const val = parseOracleDisplayPrice(pt?.basketPrice);
      if (ts != null && val != null) {
        byTimestamp.set(ts, val);
      }
    }
  }

  const currentTs = parseOracleTimestampSec(observedAt);
  const currentVal = parseOracleDisplayPrice(currentBasketPrice);
  const sorted = [...byTimestamp.entries()]
    .sort((a, b) => a[0] - b[0])
    .map(([ts, val]) => ({ ts, val }));

  if (sorted.length > 0 && currentTs != null && currentVal != null) {
    const last = sorted[sorted.length - 1];
    if (currentTs > last.ts) {
      sorted.push({ ts: currentTs, val: currentVal });
    } else if (currentTs === last.ts) {
      sorted[sorted.length - 1] = { ts: currentTs, val: currentVal };
    }
  }

  const points = downsampleSeries(sorted, 120);
  if (points.length < 2) return '';

  const start = points[0];
  const end = points[points.length - 1];
  const stroke = accentOverride ?? (end.val < start.val ? '#ff572d' : '#00ff99');

  let minIdx = 0;
  let maxIdx = 0;
  for (let i = 1; i < points.length; i += 1) {
    if (points[i].val < points[minIdx].val) minIdx = i;
    if (points[i].val > points[maxIdx].val) maxIdx = i;
  }
  const rawMin = points[minIdx].val;
  const rawMax = points[maxIdx].val;
  const span = rawMax - rawMin;
  const pad = span === 0 ? Math.max(rawMax * 0.002, 0.001) : span * 0.14;
  const minVal = rawMin - pad;
  const maxVal = rawMax + pad;
  const rangeVal = Math.max(maxVal - minVal, 1e-6);

  const minTs = start.ts;
  const maxTs = end.ts;
  const tsSpan = maxTs - minTs;

  const coords = points.map((pt, idx) => {
    const xRatio = tsSpan > 0 ? (pt.ts - minTs) / tsSpan : idx / (points.length - 1);
    const x = plotX + xRatio * plotW;
    const y = plotY + (1 - (pt.val - minVal) / rangeVal) * plotH;
    return { x, y };
  });

  const linePath = buildSmoothCurvePath(coords);
  const areaPath = `${linePath} L${coords[coords.length - 1].x.toFixed(1)},${String(plotY + plotH)} L${coords[0].x.toFixed(1)},${String(plotY + plotH)} Z`;
  const baselineY = plotY + (1 - (start.val - minVal) / rangeVal) * plotH;
  const lastIdx = coords.length - 1;
  const highPt = coords[maxIdx];
  const lowPt = coords[minIdx];

  const resolveAnchor = (px) => {
    if (px <= plotX + 40) return { x: plotX, anchor: 'start' };
    if (px >= plotX + plotW - 40) return { x: plotX + plotW, anchor: 'end' };
    return { x: px, anchor: 'middle' };
  };

  const highText = rawMax.toFixed(4);
  const lowText = rawMin.toFixed(4);
  const highPos = resolveAnchor(highPt.x);
  const lowPos = resolveAnchor(lowPt.x);
  const highLabelY = Math.max(166, highPt.y - 20);
  const lowLabelY = Math.min(386, lowPt.y + 31);

  const dotIndices = new Set([lastIdx]);
  if (highText !== lowText) {
    dotIndices.add(maxIdx);
    dotIndices.add(minIdx);
  }
  const dotsSvg = [...dotIndices]
    .map((idx) => {
      const pt = coords[idx];
      return `<circle cx="${pt.x.toFixed(1)}" cy="${pt.y.toFixed(1)}" r="11" fill="${stroke}" fill-opacity="0.18" />
    <circle cx="${pt.x.toFixed(1)}" cy="${pt.y.toFixed(1)}" r="4.5" fill="${stroke}" />`;
    })
    .join('\n    ');

  const calloutsSvg =
    highText !== lowText
      ? `<text x="${highPos.x.toFixed(1)}" y="${highLabelY.toFixed(1)}" text-anchor="${highPos.anchor}" fill="${stroke}" font-family="${MONO_FONT}" font-size="18" font-weight="700">${escapeXml(highText)}</text>
    <text x="${lowPos.x.toFixed(1)}" y="${lowLabelY.toFixed(1)}" text-anchor="${lowPos.anchor}" fill="${stroke}" font-family="${MONO_FONT}" font-size="18" font-weight="700">${escapeXml(lowText)}</text>`
      : `<text x="${String(Math.round(plotX + plotW / 2))}" y="${(highPt.y - 16).toFixed(1)}" text-anchor="middle" fill="${stroke}" font-family="${MONO_FONT}" font-size="18" font-weight="700">${escapeXml(highText)}</text>`;

  const peakOnRight = highPt.x >= plotX + plotW / 2;
  const tagX = peakOnRight ? plotX : plotX + plotW;
  const tagAnchor = peakOnRight ? 'start' : 'end';

  return `<g data-chart="oracle-24h">
    <defs>
      <linearGradient id="oracle-24h-area" x1="0" y1="0" x2="0" y2="1">
        <stop offset="0%" stop-color="${stroke}" stop-opacity="0.22" />
        <stop offset="72%" stop-color="${stroke}" stop-opacity="0.05" />
        <stop offset="100%" stop-color="${stroke}" stop-opacity="0" />
      </linearGradient>
    </defs>
    <text x="${String(tagX)}" y="156" text-anchor="${tagAnchor}" fill="#aa98a0" font-family="${MONO_FONT}" font-size="14" font-weight="700" letter-spacing="1.4">24H</text>
    <line x1="${String(plotX)}" y1="${baselineY.toFixed(1)}" x2="${String(plotX + plotW)}" y2="${baselineY.toFixed(1)}" stroke="#aa98a0" stroke-opacity="0.22" stroke-width="1" stroke-dasharray="3 5" />
    <path d="${areaPath}" fill="url(#oracle-24h-area)" />
    <path d="${linePath}" fill="none" stroke="${stroke}" stroke-width="3.2" stroke-linejoin="round" stroke-linecap="round" />
    ${dotsSvg}
    ${calloutsSvg}
  </g>`;
}

function renderOracleChangePill(x, y, change24hBps, accent) {
  const absPct = `${(Math.abs(change24hBps) / 100).toFixed(2)}%`;
  const hasArrow = change24hBps !== 0;
  const width = Math.round(Math.max(104, (absPct.length + (hasArrow ? 2 : 0)) * 10.6 + 34));
  const triX = x + 16;
  const triSvg =
    change24hBps > 0
      ? `<polygon points="${String(triX)},${String(y + 21)} ${String(triX + 5)},${String(y + 12)} ${String(triX + 10)},${String(y + 21)}" fill="${accent}" />`
      : change24hBps < 0
        ? `<polygon points="${String(triX)},${String(y + 13)} ${String(triX + 10)},${String(y + 13)} ${String(triX + 5)},${String(y + 22)}" fill="${accent}" />`
        : '';
  const textX = hasArrow ? Math.round(x + width / 2 + 7) : Math.round(x + width / 2);
  return `<g>
    <rect x="${String(x)}" y="${String(y)}" width="${String(width)}" height="34" fill="${accent}22" stroke="${accent}88" stroke-width="1.2" />
    ${triSvg}
    <text x="${String(textX)}" y="${String(y + 22)}" text-anchor="middle" fill="${accent}" font-family="${MONO_FONT}" font-size="14" font-weight="700" letter-spacing="1.2">${escapeXml(absPct)}</text>
  </g>`;
}

function renderTierBadge(tier, cx, cy) {
  const officialPaths = getOfficialBadgePaths(tier);
  if (!officialPaths || !tier) return '';

  const palette = resolveTierPalette(tier);
  const size = 188;
  const scale = size / 166;
  const left = Math.round(cx - size / 2);
  const top = Math.round(cy - size / 2);

  return `<g>
    <circle cx="${String(cx)}" cy="${String(cy)}" r="108" fill="${palette.glow}" fill-opacity="0.14" />
    <circle cx="${String(cx)}" cy="${String(cy)}" r="98" fill="none" stroke="${palette.primary}" stroke-opacity="0.45" stroke-width="1.5" />
    <g transform="translate(${String(left)}, ${String(top)}) scale(${scale.toFixed(4)})">
      ${officialPaths}
    </g>
    <text x="${String(cx)}" y="${String(cy + 130)}" text-anchor="middle" fill="${palette.primary}" font-family="${MONO_FONT}" font-size="18" font-weight="700" letter-spacing="3.2">${escapeXml(String(tier).toUpperCase())}</text>
  </g>`;
}

function formatCompactUsdValue(dollars) {
  if (!Number.isFinite(dollars)) return '—';
  const abs = Math.abs(dollars);
  const sign = dollars < 0 ? '-' : '';
  if (abs >= 1_000_000_000) return `${sign}${(abs / 1_000_000_000).toFixed(2)}B`;
  if (abs >= 1_000_000) return `${sign}${(abs / 1_000_000).toFixed(2)}M`;
  if (abs >= 1_000) return `${sign}${(abs / 1_000).toFixed(2)}K`;
  return `${sign}${abs.toFixed(2)}`;
}

function formatMonthDayYear(isoOrUnix) {
  if (isoOrUnix == null) return null;
  const date = typeof isoOrUnix === 'number' ? new Date(isoOrUnix * 1000) : new Date(isoOrUnix);
  if (Number.isNaN(date.getTime())) return null;
  const months = ['Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', 'Jul', 'Aug', 'Sep', 'Oct', 'Nov', 'Dec'];
  return `${String(date.getUTCDate())} ${months[date.getUTCMonth()]} ${String(date.getUTCFullYear())}`;
}

function renderLifetimeBalanceChart(balancePoints, fallbackValues) {
  const boxX = 532;
  const boxY = 132;
  const boxW = 608;
  const boxH = 252;
  const plotX = boxX + 22;
  const plotY = boxY + 52;
  const plotW = boxW - 44;
  const plotH = 146;

  const normalized =
    Array.isArray(balancePoints) && balancePoints.length > 0
      ? [...balancePoints]
          .map((pt) => ({ ts: Number(pt?.timestamp), val: Number(pt?.balanceAssets) / 1_000_000 }))
          .filter((pt) => Number.isFinite(pt.ts) && Number.isFinite(pt.val))
          .sort((a, b) => a.ts - b.ts)
      : (Array.isArray(fallbackValues) ? fallbackValues : [])
          .filter((v) => Number.isFinite(v))
          .map((val, idx) => ({ ts: idx, val }));

  if (normalized.length < 2) {
    const emptySvg = `<g>
      <rect x="${String(boxX)}" y="${String(boxY)}" width="${String(boxW)}" height="${String(boxH)}" fill="#3b212d" fill-opacity="0.52" stroke="#ffab96" stroke-opacity="0.26" stroke-width="1" />
      <text x="${String(plotX)}" y="${String(boxY + 30)}" fill="#aa98a0" font-family="${SANS_FONT}" font-size="13" font-weight="700" letter-spacing="1.3">LIFE-LONG BALANCE</text>
      <text x="${String(Math.round(boxX + boxW / 2))}" y="${String(Math.round(boxY + boxH / 2 + 10))}" text-anchor="middle" fill="#aa98a0" font-family="${SANS_FONT}" font-size="15" font-weight="500">Awaiting life-long balance history</text>
    </g>`;
    return { svg: emptySvg, accent: '#ffab96', startLabel: null };
  }

  const start = normalized[0];
  const end = normalized[normalized.length - 1];
  const stroke = end.val < start.val ? '#ff572d' : '#00ff99';
  const vals = normalized.map((pt) => pt.val);
  const rawMin = Math.min(...vals);
  const rawMax = Math.max(...vals);
  const span = rawMax - rawMin;
  const pad = span === 0 ? Math.max(rawMax * 0.08, 10) : span * 0.14;
  const minVal = Math.max(0, rawMin - pad);
  const maxVal = rawMax + pad;
  const rangeVal = Math.max(maxVal - minVal, 1);

  const minTs = start.ts;
  const maxTs = end.ts;
  const tsSpan = Math.max(maxTs - minTs, 1);
  const useTimestamps = Array.isArray(balancePoints) && balancePoints.length >= 2 && maxTs > minTs;

  const coords = normalized.map((pt, idx) => {
    const xRatio = useTimestamps ? (pt.ts - minTs) / tsSpan : idx / (normalized.length - 1);
    const x = plotX + xRatio * plotW;
    const y = plotY + (1 - (pt.val - minVal) / rangeVal) * plotH;
    return { x, y };
  });

  const linePath = coords
    .map((pt, idx) =>
      idx === 0
        ? `M${pt.x.toFixed(1)},${pt.y.toFixed(1)}`
        : `H${pt.x.toFixed(1)} V${pt.y.toFixed(1)}`,
    )
    .join(' ');
  const areaPath = `${linePath} L${coords[coords.length - 1].x.toFixed(1)},${String(plotY + plotH)} L${coords[0].x.toFixed(1)},${String(plotY + plotH)} Z`;
  const baselineY = plotY + (1 - (start.val - minVal) / rangeVal) * plotH;
  const lastPt = coords[coords.length - 1];
  const pointDots =
    coords.length <= 45
      ? coords
          .slice(0, -1)
          .map(
            (pt) =>
              `<circle cx="${pt.x.toFixed(1)}" cy="${pt.y.toFixed(1)}" r="2.6" fill="#ffab96" fill-opacity="0.8" stroke="#250917" stroke-width="1" />`,
          )
          .join('')
      : '';

  const delta = end.val - start.val;
  const pctStr =
    start.val > 0
      ? `${delta >= 0 ? '+' : ''}${((delta / start.val) * 100).toFixed(2)}%`
      : null;
  const rangeHeader = `${formatCompactUsdValue(start.val)} → ${formatCompactUsdValue(end.val)} USDG`;
  const headerRight = pctStr ? `${pctStr} · ${rangeHeader}` : rangeHeader;

  const startDate = useTimestamps ? formatMonthDayYear(start.ts) : null;
  const endDate = useTimestamps ? formatMonthDayYear(end.ts) : null;

  const svg = `<g>
    <defs>
      <linearGradient id="acct-bal-area" x1="0" y1="0" x2="0" y2="1">
        <stop offset="0%" stop-color="${stroke}" stop-opacity="0.28" />
        <stop offset="100%" stop-color="${stroke}" stop-opacity="0.02" />
      </linearGradient>
    </defs>
    <rect x="${String(boxX)}" y="${String(boxY)}" width="${String(boxW)}" height="${String(boxH)}" fill="#3b212d" fill-opacity="0.52" stroke="#ffab96" stroke-opacity="0.26" stroke-width="1" />
    <text x="${String(plotX)}" y="${String(boxY + 30)}" fill="#aa98a0" font-family="${SANS_FONT}" font-size="13" font-weight="700" letter-spacing="1.3">LIFE-LONG BALANCE</text>
    <text x="${String(plotX + plotW)}" y="${String(boxY + 30)}" text-anchor="end" fill="${stroke}" font-family="${MONO_FONT}" font-size="13" font-weight="700">${escapeXml(headerRight)}</text>
    <line x1="${String(plotX)}" y1="${String(plotY)}" x2="${String(plotX + plotW)}" y2="${String(plotY)}" stroke="#ffab96" stroke-opacity="0.1" stroke-width="1" />
    <line x1="${String(plotX)}" y1="${String(Math.round(plotY + plotH / 2))}" x2="${String(plotX + plotW)}" y2="${String(Math.round(plotY + plotH / 2))}" stroke="#ffab96" stroke-opacity="0.1" stroke-width="1" />
    <line x1="${String(plotX)}" y1="${String(plotY + plotH)}" x2="${String(plotX + plotW)}" y2="${String(plotY + plotH)}" stroke="#ffab96" stroke-opacity="0.16" stroke-width="1" />
    <line x1="${String(plotX)}" y1="${baselineY.toFixed(1)}" x2="${String(plotX + plotW)}" y2="${baselineY.toFixed(1)}" stroke="#aa98a0" stroke-opacity="0.38" stroke-width="1" stroke-dasharray="4 4" />
    <path d="${areaPath}" fill="url(#acct-bal-area)" />
    <path d="${linePath}" fill="none" stroke="${stroke}" stroke-width="2.6" stroke-linejoin="round" stroke-linecap="round" />
    ${pointDots}
    <circle cx="${lastPt.x.toFixed(1)}" cy="${lastPt.y.toFixed(1)}" r="9" fill="${stroke}" fill-opacity="0.22" />
    <circle cx="${lastPt.x.toFixed(1)}" cy="${lastPt.y.toFixed(1)}" r="4.5" fill="${stroke}" />
    <text x="${String(plotX)}" y="${String(plotY + 14)}" fill="#aa98a0" font-family="${MONO_FONT}" font-size="11">High ${escapeXml(formatCompactUsdValue(rawMax))}</text>
    <text x="${String(plotX)}" y="${String(plotY + plotH - 6)}" fill="#aa98a0" font-family="${MONO_FONT}" font-size="11">Low ${escapeXml(formatCompactUsdValue(rawMin))}</text>
    <text x="${String(plotX)}" y="${String(boxY + boxH - 18)}" fill="#aa98a0" font-family="${MONO_FONT}" font-size="12">${escapeXml(startDate ?? 'Start')}</text>
    <text x="${String(plotX + plotW)}" y="${String(boxY + boxH - 18)}" text-anchor="end" fill="#aa98a0" font-family="${MONO_FONT}" font-size="12">${escapeXml(endDate ? `${endDate} · Live` : 'Live')}</text>
  </g>`;

  return { svg, accent: stroke, startLabel: startDate };
}

function hashAvatarSeed(input, salt) {
  let h = (0x811c9dc5 ^ salt) >>> 0;
  for (let i = 0; i < input.length; i += 1) {
    h ^= input.charCodeAt(i);
    h = Math.imul(h, 0x01000193) >>> 0;
  }
  h ^= h >>> 16;
  h = Math.imul(h, 0x85ebca6b) >>> 0;
  h ^= h >>> 13;
  h = Math.imul(h, 0xc2b2ae35) >>> 0;
  h ^= h >>> 16;
  return h >>> 0;
}

function nextAvatarPrng(state) {
  state.s = (state.s + 0x6d2b79f5) >>> 0;
  let t = state.s;
  t = Math.imul(t ^ (t >>> 15), t | 1) >>> 0;
  t ^= (t + Math.imul(t ^ (t >>> 7), t | 61)) >>> 0;
  return (t ^ (t >>> 14)) >>> 0;
}

function mirrorAvatarRotation(kind, rotation) {
  const r = ((rotation % 4) + 4) % 4;
  if (kind === 'quarter' || kind === 'triangle') {
    return r === 0 ? 1 : r === 1 ? 0 : r === 2 ? 3 : 2;
  }
  if (kind === 'half') {
    return r === 1 ? 3 : r === 3 ? 1 : r;
  }
  return r;
}

function renderBauhausAvatar(address) {
  if (!address || typeof address !== 'string') return '';
  const palette = ['#FF572D', '#FFAB96', '#F2CF71', '#34D399', '#F472B6', '#FFF5F9'];
  const kinds = ['square', 'quarter', 'quarter', 'circle', 'half', 'triangle', 'empty', 'empty'];
  const normalized = address.trim().toLowerCase();
  const rng = { s: (hashAvatarSeed(normalized, 0x517cc1b7) ^ (hashAvatarSeed(normalized, 0x9e3779b9) >>> 1)) >>> 0 };
  const pIdx = nextAvatarPrng(rng) % palette.length;
  const sIdx = (pIdx + 1 + (nextAvatarPrng(rng) % (palette.length - 1))) % palette.length;
  const primary = palette[pIdx];
  const secondary = palette[sIdx];
  const colors = [primary, primary, secondary, secondary, '#4E2538'];
  const cells = [];
  let filled = 0;

  for (let row = 0; row < 3; row += 1) {
    const lk = kinds[nextAvatarPrng(rng) % kinds.length];
    const lr = nextAvatarPrng(rng) % 4;
    const lc = colors[nextAvatarPrng(rng) % colors.length];
    const ck = kinds[nextAvatarPrng(rng) % kinds.length];
    const cr = (nextAvatarPrng(rng) % 2) * 2;
    const cc = colors[nextAvatarPrng(rng) % colors.length];
    if (lk !== 'empty') filled += 2;
    if (ck !== 'empty') filled += 1;
    cells.push({ row, col: 0, kind: lk, rotation: lr, color: lc });
    cells.push({ row, col: 1, kind: ck, rotation: cr, color: cc });
    cells.push({ row, col: 2, kind: lk, rotation: mirrorAvatarRotation(lk, lr), color: lc });
  }
  if (filled < 4) {
    cells[4].kind = 'circle';
    cells[4].color = primary;
    if (cells[0].kind === 'empty') {
      cells[0].kind = 'quarter';
      cells[0].rotation = 0;
      cells[0].color = secondary;
      cells[2].kind = 'quarter';
      cells[2].rotation = 1;
      cells[2].color = secondary;
    }
  }
  const shapes = cells
    .map((c) => {
      if (c.kind === 'empty') return '';
      const x = c.col * 8;
      const y = c.row * 8;
      const r = c.rotation % 4;
      if (c.kind === 'square') return `<rect x="${String(x)}" y="${String(y)}" width="8" height="8" fill="${c.color}" />`;
      if (c.kind === 'circle') return `<circle cx="${String(x + 4)}" cy="${String(y + 4)}" r="3.2" fill="${c.color}" />`;
      if (c.kind === 'half') {
        if (r === 0) return `<rect x="${String(x)}" y="${String(y)}" width="8" height="4" fill="${c.color}" />`;
        if (r === 1) return `<rect x="${String(x + 4)}" y="${String(y)}" width="4" height="8" fill="${c.color}" />`;
        if (r === 2) return `<rect x="${String(x)}" y="${String(y + 4)}" width="8" height="4" fill="${c.color}" />`;
        return `<rect x="${String(x)}" y="${String(y)}" width="4" height="8" fill="${c.color}" />`;
      }
      if (c.kind === 'quarter') {
        if (r === 0) return `<path d="M${String(x)},${String(y)} H${String(x + 8)} A8,8 0 0 1 ${String(x)},${String(y + 8)} Z" fill="${c.color}" />`;
        if (r === 1) return `<path d="M${String(x + 8)},${String(y)} V${String(y + 8)} A8,8 0 0 1 ${String(x)},${String(y)} Z" fill="${c.color}" />`;
        if (r === 2) return `<path d="M${String(x + 8)},${String(y + 8)} H${String(x)} A8,8 0 0 1 ${String(x + 8)},${String(y)} Z" fill="${c.color}" />`;
        return `<path d="M${String(x)},${String(y + 8)} V${String(y)} A8,8 0 0 1 ${String(x + 8)},${String(y + 8)} Z" fill="${c.color}" />`;
      }
      if (r === 0) return `<polygon points="${String(x)},${String(y)} ${String(x + 8)},${String(y)} ${String(x)},${String(y + 8)}" fill="${c.color}" />`;
      if (r === 1) return `<polygon points="${String(x)},${String(y)} ${String(x + 8)},${String(y)} ${String(x + 8)},${String(y + 8)}" fill="${c.color}" />`;
      if (r === 2) return `<polygon points="${String(x + 8)},${String(y)} ${String(x + 8)},${String(y + 8)} ${String(x)},${String(y + 8)}" fill="${c.color}" />`;
      return `<polygon points="${String(x)},${String(y)} ${String(x + 8)},${String(y + 8)} ${String(x)},${String(y + 8)}" fill="${c.color}" />`;
    })
    .filter(Boolean)
    .join('');
  return `<g transform="translate(60, 552)"><rect width="24" height="24" fill="#1B0711" />${shapes}<rect x="0.5" y="0.5" width="23" height="23" fill="none" stroke="#FFAB96" stroke-opacity="0.28" stroke-width="1" /></g>`;
}

function wrapCardLines(text, maxChars, maxLines) {
  const words = String(text ?? '').trim().split(/\s+/).filter(Boolean);
  if (words.length === 0 || maxLines <= 0) return [];
  const lines = [];
  let current = '';
  let truncated = false;

  for (let i = 0; i < words.length; i += 1) {
    const word = words[i];
    const candidate = current ? `${current} ${word}` : word;
    if (candidate.length <= maxChars) {
      current = candidate;
    } else if (!current) {
      if (lines.length === maxLines - 1) {
        current = `${word.slice(0, Math.max(1, maxChars - 1)).trimEnd()}…`;
        truncated = true;
        break;
      }
      lines.push(`${word.slice(0, Math.max(1, maxChars - 1)).trimEnd()}…`);
      current = '';
    } else if (lines.length === maxLines - 1) {
      truncated = true;
      break;
    } else {
      lines.push(current);
      current = word;
    }
  }

  if (current) {
    if (truncated) {
      const trimmed =
        current.length >= maxChars
          ? current.slice(0, Math.max(1, maxChars - 1)).trimEnd()
          : current.trimEnd();
      lines.push(trimmed.endsWith('…') ? trimmed : `${trimmed}…`);
    } else if (current.length > maxChars) {
      lines.push(`${current.slice(0, Math.max(1, maxChars - 1)).trimEnd()}…`);
    } else {
      lines.push(current);
    }
  }

  return lines.slice(0, maxLines);
}

function renderSummaryRightVisual(series, longOiRaw, shortOiRaw, accent, badDebtVerifiedZero = false) {
  const boxX = 630;
  const boxW = 510;
  const validVals = Array.isArray(series)
    ? series.map((v) => (v != null && Number.isFinite(Number(v)) && Number(v) >= 0 ? Number(v) : 0))
    : [];
  const hasBars = validVals.length >= 2 && validVals.some((v) => v > 0);

  let barsSvg = '';
  if (hasBars) {
    const bars = validVals.slice(-14);
    const maxVal = Math.max(...bars, 1);
    const chartY = 198;
    const chartH = 104;
    const gap = 8;
    const barW = Math.max(10, Math.floor((boxW - gap * (bars.length - 1)) / bars.length));
    const totalBarsW = bars.length * barW + (bars.length - 1) * gap;
    const startX = boxX + (boxW - totalBarsW);
    const rects = bars
      .map((v, idx) => {
        const h = Math.max(4, Math.round((v / maxVal) * chartH));
        const x = startX + idx * (barW + gap);
        const y = chartY + chartH - h;
        const isLast = idx === bars.length - 1;
        return `<rect x="${String(x)}" y="${String(y)}" width="${String(barW)}" height="${String(h)}" fill="${accent}" fill-opacity="${isLast ? '0.95' : '0.45'}" />`;
      })
      .join('');
    barsSvg = `
      <text x="${String(boxX)}" y="182" fill="#aa98a0" font-family="${MONO_FONT}" font-size="12" font-weight="700" letter-spacing="1.2">RECENT ACTIVITY CADENCE</text>
      <line x1="${String(boxX)}" y1="${String(chartY + chartH)}" x2="${String(boxX + boxW)}" y2="${String(chartY + chartH)}" stroke="#ffab96" stroke-opacity="0.22" stroke-width="1" />
      ${rects}
    `;
  }

  const longMag = typeof longOiRaw === 'string' && /^\d+$/.test(longOiRaw) ? Number(BigInt(longOiRaw)) : 0;
  const shortMag = typeof shortOiRaw === 'string' && /^\d+$/.test(shortOiRaw) ? Number(BigInt(shortOiRaw)) : 0;
  const oiTotal = longMag + shortMag;
  const oiBarY = hasBars ? 344 : 254;
  let oiSvg = '';
  if (oiTotal > 0) {
    const longPct = (longMag / oiTotal) * 100;
    const shortPct = 100 - longPct;
    const longW = Math.max(8, Math.min(boxW - 8, Math.round((boxW * longPct) / 100)));
    const shortW = Math.max(0, boxW - longW);
    oiSvg = `
      <text x="${String(boxX)}" y="${String(oiBarY - 12)}" fill="#00ff99" font-family="${MONO_FONT}" font-size="13" font-weight="700">LONG ${longPct.toFixed(0)}%</text>
      <text x="${String(boxX + boxW)}" y="${String(oiBarY - 12)}" text-anchor="end" fill="#ff572d" font-family="${MONO_FONT}" font-size="13" font-weight="700">SHORT ${shortPct.toFixed(0)}%</text>
      <rect x="${String(boxX)}" y="${String(oiBarY)}" width="${String(boxW)}" height="12" fill="#1b0711" stroke="#ffab96" stroke-opacity="0.25" stroke-width="1" />
      <rect x="${String(boxX)}" y="${String(oiBarY)}" width="${String(longW)}" height="12" fill="#00ff99" fill-opacity="0.85" />
      <rect x="${String(boxX + longW)}" y="${String(oiBarY)}" width="${String(shortW)}" height="12" fill="#ff572d" fill-opacity="0.85" />
    `;
  } else if (!hasBars) {
    const headline = badDebtVerifiedZero ? '0 BAD DEBT · 0 ADL' : 'O(1) SOLVENCY GATE';
    oiSvg = `
      <rect x="${String(boxX)}" y="196" width="${String(boxW)}" height="156" fill="#3b212d" fill-opacity="0.32" stroke="${accent}" stroke-opacity="0.3" stroke-width="1.2" />
      <text x="${String(boxX + 26)}" y="240" fill="#aa98a0" font-family="${MONO_FONT}" font-size="13" font-weight="700" letter-spacing="1.2">SOLVENCY INVARIANT</text>
      <text x="${String(boxX + 26)}" y="286" fill="#00ff99" font-family="${MONO_FONT}" font-size="30" font-weight="700">${headline}</text>
      <text x="${String(boxX + 26)}" y="324" fill="#d8cbd0" font-family="${SANS_FONT}" font-size="16" font-weight="500">Every position bounded at entry by O(1) pool reserve gate</text>
    `;
  }

  return `<g data-chart="trading-summary">${barsSvg}${oiSvg}</g>`;
}

function renderFrame({
  accentGlow,
  eyebrow,
  footerLeftPrimary,
  footerLeftSecondary,
  footerAvatarAddress,
  footerRight,
  bodySvg,
  topAccentBar = null,
}) {
  const hasAvatar = Boolean(footerAvatarAddress);
  const leftTextX = hasAvatar ? 96 : 60;
  const secondaryX = leftTextX + Math.min(400, String(footerLeftPrimary).length * 11 + 26);
  return `<svg xmlns="http://www.w3.org/2000/svg" width="${String(OG_CARD_WIDTH)}" height="${String(OG_CARD_HEIGHT)}" viewBox="0 0 ${String(OG_CARD_WIDTH)} ${String(OG_CARD_HEIGHT)}">
  <defs>
    <linearGradient id="bg-grad" x1="0" y1="0" x2="1" y2="1">
      <stop offset="0%" stop-color="#19040f" />
      <stop offset="55%" stop-color="#250917" />
      <stop offset="100%" stop-color="#2f0d1e" />
    </linearGradient>
    <radialGradient id="ambient-glow" cx="80%" cy="18%" r="55%">
      <stop offset="0%" stop-color="${accentGlow}" stop-opacity="0.26" />
      <stop offset="100%" stop-color="${accentGlow}" stop-opacity="0" />
    </radialGradient>
    <pattern id="grid-lines" width="48" height="48" patternUnits="userSpaceOnUse">
      <path d="M 48 0 L 0 0 0 48" fill="none" stroke="#ffab96" stroke-opacity="0.06" stroke-width="1" />
    </pattern>
  </defs>
  <rect width="${String(OG_CARD_WIDTH)}" height="${String(OG_CARD_HEIGHT)}" fill="url(#bg-grad)" />
  <rect width="${String(OG_CARD_WIDTH)}" height="${String(OG_CARD_HEIGHT)}" fill="url(#grid-lines)" />
  <rect width="${String(OG_CARD_WIDTH)}" height="${String(OG_CARD_HEIGHT)}" fill="url(#ambient-glow)" />
  ${topAccentBar ? `<rect x="0" y="0" width="${String(OG_CARD_WIDTH)}" height="6" fill="${topAccentBar}" />` : ''}

  <g transform="translate(600, 315) scale(1.0345) translate(-600, -315)">
    ${renderBrandLockup()}
    ${eyebrow ? `<text x="1140" y="76" text-anchor="end" fill="#ffab96" font-family="${MONO_FONT}" font-size="14" font-weight="700" letter-spacing="1.6">${escapeXml(eyebrow.toUpperCase())}</text>` : ''}

    ${bodySvg}

    ${hasAvatar ? renderBauhausAvatar(footerAvatarAddress) : ''}
    <text x="${String(leftTextX)}" y="570" fill="#fff5f9" font-family="${SANS_FONT}" font-size="18" font-weight="700">${escapeXml(footerLeftPrimary)}</text>
    ${footerLeftSecondary ? `<text x="${String(secondaryX)}" y="570" fill="#aa98a0" font-family="${MONO_FONT}" font-size="15" font-weight="700">${escapeXml(footerLeftSecondary)}</text>` : ''}
    <text x="1140" y="570" text-anchor="end" fill="#ffab96" font-family="${MONO_FONT}" font-size="15" font-weight="700">${escapeXml(footerRight)}</text>
  </g>
</svg>`;
}

export function buildDefaultOgSvg() {
  const stats = [
    { label: 'Execution', value: 'Fill & Latency', accent: '#00ff99' },
    { label: 'Liquidity Ops', value: 'LP Forensics', accent: '#ffab96' },
    { label: 'Keepers', value: 'Permissionless', accent: '#f2cf71' },
    { label: 'Divisions', value: 'Weekly Tiers', accent: '#fff5f9' },
  ];
  const body = `
    ${renderPill(60, 142, 'PROTOCOL INTELLIGENCE', '#3b212d', '#ffab9666', '#fff5f9')}
    ${renderPill(324, 142, 'ARBITRUM PERPS', '#00ff9922', '#00ff9988', '#00ff99')}
    <text x="60" y="256" fill="#fff5f9" font-family="${SANS_FONT}" font-size="64" font-weight="700">Verifiable On-Chain</text>
    <text x="60" y="330" fill="#ffab96" font-family="${SANS_FONT}" font-size="64" font-weight="700">Perps &amp; LP Analytics</text>
    <text x="60" y="376" fill="#d8cbd0" font-family="${SANS_FONT}" font-size="21" font-weight="500">Execution receipts, LP epoch settlement audits, trader profiles, and Divisions.</text>
    ${renderMetricRibbon(stats, 412)}
  `;
  return renderFrame({
    accentGlow: '#ff572d',
    eyebrow: 'Protocol, Trader & LP Analytics',
    footerLeftPrimary: 'Plether Protocol',
    footerLeftSecondary: 'USDG Perpetuals',
    footerRight: 'Arbitrum',
    bodySvg: body,
  });
}

export function buildOgCardSvg(data) {
  if (!data || data.kind === 'default') return buildDefaultOgSvg();
  if (data.kind === 'macro_matrix') return buildMacroMatrixCardSvg(data);
  if (data.kind === 'macro_recap') return buildMacroRecapCardSvg(data);
  if (data.kind === 'macro_schedule') return buildMacroOgScheduleSvg(data);

  const networkTag = data.releaseVersion
    ? `${data.networkName} · ${data.releaseVersion}`
    : data.networkName;

  if (data.kind === 'trade') {
    const pnl = formatSignedUsdg(data.realizedPnlAssets);
    const color = toneHex(pnl.tone);
    const roi = computeRoePercent(data.realizedPnlAssets, data.notionalAssets);
    const sideText = data.side ? String(data.side).toUpperCase() : 'PERP';
    const sideBg = data.side === 'short' ? '#ff572d26' : '#00ff9922';
    const sideFg = data.side === 'short' ? '#ff572d' : '#00ff99';
    const stats = [
      { label: 'Close price', value: data.price ? formatPrice18(data.price) : '—' },
      { label: 'Quantity closed', value: data.sizeDelta ? formatPlxyQty(data.sizeDelta) : '—' },
      { label: 'Notional', value: data.notionalAssets ? formatCompactUsdg(data.notionalAssets) : '—' },
      { label: 'Executed (UTC)', value: formatUtcShort(data.occurredAt) },
    ];
    const body = `
      ${renderPill(60, 134, data.market || 'PLXY-PERP', '#3b212d', '#ffab9666', '#fff5f9')}
      ${renderPill(218, 134, `CLOSED ${sideText}`, sideBg, `${sideFg}88`, sideFg)}
      <text x="60" y="220" fill="#aa98a0" font-family="${SANS_FONT}" font-size="16" font-weight="700" letter-spacing="1.4">REALIZED PNL</text>
      <text x="60" y="308" fill="${color}" font-family="${MONO_FONT}" font-size="72" font-weight="700">${escapeXml(pnl.text)}</text>
      ${roi ? `<text x="60" y="358" fill="${color}" font-family="${MONO_FONT}" font-size="24" font-weight="700">${escapeXml(roi)} on notional</text>` : ''}
      ${renderMetricRibbon(stats, 412)}
    `;
    const footerRight = data.txHash
      ? `tx ${shortAddress(data.txHash)} · ${networkTag}`
      : networkTag;
    return renderFrame({
      accentGlow: color,
      eyebrow: 'Closed Position Receipt',
      footerLeftPrimary: data.traderLabel,
      footerLeftSecondary: shortAddress(data.account),
      footerAvatarAddress: data.account,
      footerRight,
      bodySvg: body,
    });
  }

  if (data.kind === 'open_trade') {
    const sideText = data.side ? String(data.side).toUpperCase() : 'PERP';
    const sideFg = data.side === 'short' ? '#ff572d' : '#00ff99';
    const sideBg = data.side === 'short' ? '#ff572d26' : '#00ff9922';
    const heroText = data.notionalAssets
      ? formatUsdgAssets(data.notionalAssets)
      : data.sizeDelta
        ? formatPlxyQty(data.sizeDelta)
        : 'Position Opened';
    const heroFontSize = heroText.length <= 15 ? 70 : heroText.length <= 20 ? 56 : 46;
    const stats = [
      { label: 'Entry price', value: data.price ? formatPrice18(data.price) : '—' },
      { label: 'Quantity opened', value: data.sizeDelta ? formatPlxyQty(data.sizeDelta) : '—' },
      { label: 'Executed (UTC)', value: formatUtcShort(data.occurredAt) },
    ];
    const body = `
      ${renderPill(60, 134, data.market || 'PLXY-PERP', '#3b212d', '#ffab9666', '#fff5f9')}
      ${renderPill(218, 134, `OPENED ${sideText}`, sideBg, `${sideFg}88`, sideFg)}
      <text x="60" y="220" fill="#aa98a0" font-family="${SANS_FONT}" font-size="16" font-weight="700" letter-spacing="1.4">${data.notionalAssets ? 'NOTIONAL EXPOSURE' : 'OPENED POSITION'}</text>
      <text x="60" y="308" fill="${sideFg}" font-family="${MONO_FONT}" font-size="${String(heroFontSize)}" font-weight="700">${escapeXml(heroText)}</text>
      <text x="60" y="358" fill="#d8cbd0" font-family="${MONO_FONT}" font-size="20" font-weight="700">Verified on-chain perpetual fill</text>
      ${renderMetricRibbon(stats, 412)}
    `;
    const footerRight = data.txHash
      ? `tx ${shortAddress(data.txHash)} · ${networkTag}`
      : networkTag;
    return renderFrame({
      accentGlow: sideFg,
      eyebrow: 'Opened Position Receipt',
      footerLeftPrimary: data.traderLabel,
      footerLeftSecondary: shortAddress(data.account),
      footerAvatarAddress: data.account,
      footerRight,
      bodySvg: body,
    });
  }

  if (data.kind === 'position') {
    const upnl = formatSignedUsdg(data.unrealizedPnlAssets);
    const color = data.liquidatable ? '#ff572d' : toneHex(upnl.tone);
    const roe = computeRoePercent(data.unrealizedPnlAssets, data.marginAssets);
    const sideUpper = String(data.side || 'open').toUpperCase();
    const sideFg = data.side === 'short' ? '#ff572d' : '#00ff99';
    const healthColor = data.liquidatable ? '#ff572d' : '#00ff99';
    const stats = [
      { label: 'Position size', value: formatPlxyQty(data.size) },
      { label: 'Entry price', value: formatPrice18(data.entryPrice) },
      { label: 'Margin posted', value: formatCompactUsdg(data.marginAssets) },
      {
        label: 'Health',
        value: data.liquidatable ? 'Liquidatable' : 'Healthy',
        accent: healthColor,
        dotColor: healthColor,
      },
    ];
    const body = `
      ${renderPill(60, 134, data.market || 'PLXY-PERP', '#3b212d', '#ffab9666', '#fff5f9')}
      ${renderPill(218, 134, `OPEN ${sideUpper}`, `${sideFg}22`, `${sideFg}88`, sideFg)}
      <text x="60" y="220" fill="#aa98a0" font-family="${SANS_FONT}" font-size="16" font-weight="700" letter-spacing="1.4">UNREALIZED PNL</text>
      <text x="60" y="308" fill="${color}" font-family="${MONO_FONT}" font-size="72" font-weight="700">${escapeXml(upnl.text)}</text>
      ${roe ? `<text x="60" y="358" fill="${color}" font-family="${MONO_FONT}" font-size="26" font-weight="700">${escapeXml(roe)} ROE</text>` : ''}
      ${renderMetricRibbon(stats, 412)}
    `;
    return renderFrame({
      accentGlow: color,
      eyebrow: 'Live Perpetual Position',
      footerLeftPrimary: data.traderLabel,
      footerLeftSecondary: shortAddress(data.account),
      footerAvatarAddress: data.account,
      footerRight: `CfdEngineAccountLens · ${networkTag}`,
      bodySvg: body,
    });
  }

  if (data.kind === 'position_lifecycle') {
    const netPnl = formatSignedUsdg(data.netPnlAssets);
    const color = data.status === 'liquidated' ? '#ff572d' : toneHex(netPnl.tone);
    const sideUpper = String(data.side || 'unknown').toUpperCase();
    const statusUpper = String(data.status || 'open').toUpperCase();
    const sideFg = data.side === 'short' ? '#ff572d' : '#00ff99';
    const roiText =
      data.roiBps != null && Number.isFinite(Number(data.roiBps))
        ? `${Number(data.roiBps) > 0 ? '+' : ''}${(Number(data.roiBps) / 100).toFixed(2)}% ROI before costs`
        : null;
    const subParts = [
      `${formatPrice18(data.entryPrice)} → ${data.exitOrMarkPrice ? formatPrice18(data.exitOrMarkPrice) : 'Open'}`,
      `Held ${String(data.durationLabel || '—')}`,
    ];
    if (roiText) subParts.unshift(roiText);
    const mfeCompact = `+${formatCompactUsdg(data.mfePnlAssets).replace(' USDG', '')}`;
    const maeCompact = formatCompactUsdg(data.maePnlAssets);
    const stats = [
      { label: 'Peak notional', value: formatCompactUsdg(data.peakNotionalAssets) },
      { label: 'Max leverage', value: String(data.maxLeverageLabel || '—'), accent: '#ffab96' },
      {
        label: 'Excursion (MFE / MAE)',
        value: `${mfeCompact} / ${maeCompact}`,
        renderVisual: renderExcursionMicroBar(data.mfePnlAssets, data.maePnlAssets, mfeCompact, maeCompact),
      },
      {
        label: data.status === 'open' ? 'Liq buffer' : 'Closest liq',
        value: String(data.liqBufferLabel || '—'),
        accent: data.status === 'liquidated' ? '#ff572d' : undefined,
      },
    ];
    const pnlFontSize = netPnl.text.length <= 14 ? 70 : netPnl.text.length <= 18 ? 56 : 46;
    const sidePillText = `${statusUpper} ${sideUpper}`;
    const body = `
      ${renderPill(60, 134, data.market || 'PLXY-PERP', '#3b212d', '#ffab9666', '#fff5f9')}
      ${renderPill(218, 134, sidePillText, `${sideFg}22`, `${sideFg}88`, sideFg)}
      <text x="60" y="220" fill="#aa98a0" font-family="${SANS_FONT}" font-size="16" font-weight="700" letter-spacing="1.4">${data.status === 'open' ? 'DIRECTIONAL PNL (INCL. UNREALIZED)' : data.status === 'liquidated' ? 'ESTIMATED LIQUIDATION PNL' : 'DIRECTIONAL REALIZED PNL'}</text>
      <text x="60" y="304" fill="${color}" font-family="${MONO_FONT}" font-size="${String(pnlFontSize)}" font-weight="700">${escapeXml(netPnl.text)}</text>
      <text x="60" y="356" fill="#d8cbd0" font-family="${MONO_FONT}" font-size="22" font-weight="700">${escapeXml(subParts.join(' · '))}</text>
      ${renderMetricRibbon(stats, 412)}
    `;
    return renderFrame({
      accentGlow: color,
      eyebrow: 'Position Lifecycle Audit',
      footerLeftPrimary: data.traderLabel,
      footerLeftSecondary: shortAddress(data.account),
      footerAvatarAddress: data.account,
      footerRight: `${String(data.positionId)} · ${networkTag}`,
      bodySvg: body,
    });
  }

  if (data.kind === 'division') {
    const tierPalette = resolveTierPalette(data.tier);
    const rankHeadline = data.rank !== null && data.rank !== undefined ? `RANK #${String(data.rank)}` : 'ACTIVE TRADER';
    const returnLabel = String(data.weeklyReturnLabel ?? '0.00%');
    const returnColor = returnLabel.startsWith('-') || returnLabel.startsWith('−')
      ? '#ff572d'
      : returnLabel === '—'
        ? '#aa98a0'
        : '#00ff99';
    const pnlText = data.weeklyPnlAssets ? formatSignedUsdg(data.weeklyPnlAssets).text : null;
    const activeDays = Number(data.activeDays ?? 0);
    const qualified = activeDays >= 1;
    const thirdCol = data.tier
      ? !data.provisional
        ? {
            label: 'Result audit',
            value: data.rank !== null && data.rank !== undefined ? 'Verified & ranked' : 'Audited',
            accent: '#00ff99',
            dotColor: '#00ff99',
          }
        : {
            label: 'Qualification',
            value: qualified ? 'Qualified' : 'In progress',
            accent: qualified ? '#00ff99' : '#ffab96',
            dotColor: qualified ? '#00ff99' : '#ffab96',
          }
      : {
          label: 'Division badge',
          value: 'Pending Monday',
          accent: tierPalette.primary,
        };
    const stats = [
      {
        label: 'Active FX sessions',
        value: `${String(activeDays)} / 5`,
        renderVisual: renderFxSessionPips(activeDays, qualified ? '#00ff99' : '#ffab96'),
      },
      pnlText
        ? { label: 'Weekly PnL', value: pnlText, accent: returnColor }
        : { label: 'Scoring cutoff', value: 'Fri 21:00 UTC' },
      thirdCol,
    ];
    const badgeTag = data.movement && data.movement !== 'unchanged'
      ? String(data.movement).toUpperCase()
      : data.provisional
        ? 'LIVE WEEK'
        : 'PUBLISHED';
    const weekLabel = data.weekLabel || 'Current Week';
    const body = `
      ${renderPill(60, 134, weekLabel, '#3b212d', '#ffab9666', '#fff5f9')}
      ${renderPill(60 + pillWidth(weekLabel) + 14, 134, badgeTag, `${tierPalette.primary}22`, `${tierPalette.primary}88`, tierPalette.primary)}
      <text x="60" y="226" fill="#aa98a0" font-family="${SANS_FONT}" font-size="16" font-weight="700" letter-spacing="1.4">PLETHER DIVISIONS</text>
      <text x="60" y="308" fill="#fff5f9" font-family="${MONO_FONT}" font-size="72" font-weight="700">${escapeXml(rankHeadline)}</text>
      <text x="60" y="358" fill="${returnColor}" font-family="${MONO_FONT}" font-size="28" font-weight="700">${escapeXml(returnLabel)} weekly return</text>
      ${renderTierBadge(data.tier, 990, 200)}
      ${renderMetricRibbon(stats, 412)}
    `;
    const eyebrow = data.tier ? '' : 'Plether Divisions Live Standing';
    return renderFrame({
      accentGlow: tierPalette.glow,
      eyebrow,
      footerLeftPrimary: data.traderLabel,
      footerLeftSecondary: shortAddress(data.account),
      footerAvatarAddress: data.account,
      footerRight: data.networkName,
      bodySvg: body,
    });
  }

  if (data.kind === 'liquidity_efficiency') {
    const parseAmt = (raw) => {
      if (typeof raw !== 'string' || !/^-?\d+$/.test(raw)) return 0;
      const n = Number(raw) / 1_000_000;
      return Number.isFinite(n) ? n : 0;
    };
    const formatTurnover = (x100) => {
      if (x100 == null || !Number.isFinite(Number(x100))) return '—';
      const x = Number(x100) / 100;
      if (x >= 100) return `${x.toFixed(0)}×`;
      if (x >= 10) return `${x.toFixed(1)}×`;
      return `${x.toFixed(2)}×`;
    };
    const formatBpsPct = (bps) =>
      bps != null && Number.isFinite(Number(bps)) ? `${(Number(bps) / 100).toFixed(2)}%` : '—';

    const primaryIs24h = data.turnover24hX100 != null;
    const heroRatio = formatTurnover(primaryIs24h ? data.turnover24hX100 : data.turnover7dAvgDailyX100);
    const heroLabel = primaryIs24h ? '24H VOLUME / POOL' : '7D AVG DAILY VOL / POOL';
    const avg7dText =
      data.turnover7dAvgDailyX100 != null ? `${formatTurnover(data.turnover7dAvgDailyX100)} / d` : '—';
    const takeRateText =
      data.effectiveTakeRate7dBpsX100 != null
        ? `${(Number(data.effectiveTakeRate7dBpsX100) / 100).toFixed(2)} bps`
        : '—';
    const yieldText =
      data.annualizedFeeYield7dBps != null
        ? `${(Number(data.annualizedFeeYield7dBps) / 100).toFixed(2)}% APR`
        : '—';

    const grossOiPct = data.grossOiToPoolBps != null ? Number(data.grossOiToPoolBps) / 100 : null;
    const oiBadgeTone =
      grossOiPct == null
        ? { bg: '#3b212d', border: '#ffab9666', fg: '#d8cbd0' }
        : grossOiPct > 150
          ? { bg: '#ff572d22', border: '#ff572d99', fg: '#ff572d' }
          : grossOiPct > 100
            ? { bg: '#f2cf7122', border: '#f2cf7199', fg: '#f2cf71' }
            : { bg: '#00ff991f', border: '#00ff9988', fg: '#00ff99' };
    const oiBadgeLabel =
      grossOiPct != null ? `OI ${grossOiPct.toFixed(1)}% OF POOL` : 'OI LIVE';

    const longNum = parseAmt(data.currentLongOiAssets);
    const shortNum = parseAmt(data.currentShortOiAssets);
    const grossNum = Math.max(0, longNum + shortNum);
    const longShare = grossNum > 0 ? Math.max(0.04, Math.min(0.96, longNum / grossNum)) : 0.5;
    const netSkewNum = parseAmt(data.currentNetSkewAssets);
    const skewDir = netSkewNum > 0 ? 'Long' : netSkewNum < 0 ? 'Short' : 'Balanced';
    const skewLabel =
      data.netSkewToPoolBps != null
        ? `${netSkewNum >= 0 ? '+' : '−'}${(Number(data.netSkewToPoolBps) / 100).toFixed(2)}% ${skewDir}`
        : skewDir;

    const senNum = parseAmt(data.seniorTvlAssets);
    const junNum = parseAmt(data.juniorTvlAssets);
    const tvlSum = senNum + junNum;
    const senShare = tvlSum > 0 ? Math.max(0.06, Math.min(0.94, senNum / tvlSum)) : 0.5;
    const poolTvlText = data.poolTvlAssets ? formatCompactUsdg(data.poolTvlAssets) : '—';

    const boxX = 540;
    const boxY = 126;
    const boxW = 600;
    const boxH = 256;
    const plotX = boxX + 24;
    const plotY = boxY + 46;
    const plotW = boxW - 48;
    const plotH = 104;

    const rawSeries = Array.isArray(data.turnoverSeriesX100)
      ? data.turnoverSeriesX100.map((v) => (v != null && Number.isFinite(Number(v)) && Number(v) >= 0 ? Number(v) / 100 : 0))
      : [];
    const bars = rawSeries.length > 0 ? rawSeries.slice(-28) : [0.4, 0.8, 1.1, 0.9, 1.4, 1.2, 0.7];
    const peakTurn = Math.max(1, ...bars);
    const refOneY = plotY + plotH - (1 / (peakTurn * 1.12)) * plotH;
    const stepX = plotW / bars.length;
    const barW = Math.max(4, Math.min(18, stepX * 0.62));
    const barsSvg = bars
      .map((val, idx) => {
        const h = Math.max(2, (val / (peakTurn * 1.12)) * plotH);
        const bx = plotX + idx * stepX + (stepX - barW) / 2;
        const by = plotY + plotH - h;
        const isLast = idx === bars.length - 1;
        return `<rect x="${bx.toFixed(1)}" y="${by.toFixed(1)}" width="${barW.toFixed(1)}" height="${h.toFixed(1)}" fill="${isLast ? '#ff572d' : '#ffab96'}" fill-opacity="${isLast ? '0.95' : '0.62'}" />`;
      })
      .join('');

    const oiBarY = boxY + 206;
    const oiLongW = Math.round(plotW * longShare);
    const oiShortW = Math.max(0, plotW - oiLongW);
    const oiHeaderRight = `${formatCompactUsdg(data.currentGrossOiAssets)} · ${skewLabel}`;

    const visualPanelSvg = `<g>
      <rect x="${String(boxX)}" y="${String(boxY)}" width="${String(boxW)}" height="${String(boxH)}" fill="#3b212d" fill-opacity="0.46" stroke="#ffab96" stroke-opacity="0.24" stroke-width="1" />
      <text x="${String(plotX)}" y="${String(boxY + 28)}" fill="#aa98a0" font-family="${SANS_FONT}" font-size="12" font-weight="700" letter-spacing="1.3">DAILY TURNOVER VELOCITY (VOL / POOL)</text>
      <text x="${String(plotX + plotW)}" y="${String(boxY + 28)}" text-anchor="end" fill="#ffab96" font-family="${MONO_FONT}" font-size="12" font-weight="700">Peak ${escapeXml(peakTurn.toFixed(2))}×</text>
      <line x1="${String(plotX)}" y1="${refOneY.toFixed(1)}" x2="${String(plotX + plotW)}" y2="${refOneY.toFixed(1)}" stroke="#f2cf71" stroke-opacity="0.45" stroke-width="1" stroke-dasharray="4 4" />
      <text x="${String(plotX + plotW)}" y="${(refOneY - 4).toFixed(1)}" text-anchor="end" fill="#f2cf71" font-family="${MONO_FONT}" font-size="10" font-weight="700">1.0×/d</text>
      <line x1="${String(plotX)}" y1="${String(plotY + plotH)}" x2="${String(plotX + plotW)}" y2="${String(plotY + plotH)}" stroke="#ffab96" stroke-opacity="0.2" stroke-width="1" />
      ${barsSvg}
      <line x1="${String(plotX)}" y1="${String(boxY + 170)}" x2="${String(plotX + plotW)}" y2="${String(boxY + 170)}" stroke="#ffab96" stroke-opacity="0.16" stroke-width="1" />
      <text x="${String(plotX)}" y="${String(boxY + 194)}" fill="#aa98a0" font-family="${SANS_FONT}" font-size="12" font-weight="700" letter-spacing="1.2">OPEN INTEREST SPLIT</text>
      <text x="${String(plotX + plotW)}" y="${String(boxY + 194)}" text-anchor="end" fill="#fff5f9" font-family="${MONO_FONT}" font-size="12" font-weight="700">${escapeXml(oiHeaderRight)}</text>
      <rect x="${String(plotX)}" y="${String(oiBarY)}" width="${String(plotW)}" height="12" fill="#250917" stroke="#ffab96" stroke-opacity="0.22" stroke-width="0.8" />
      <rect x="${String(plotX)}" y="${String(oiBarY)}" width="${String(oiLongW)}" height="12" fill="#00ff99" fill-opacity="0.85" />
      <rect x="${String(plotX + oiLongW)}" y="${String(oiBarY)}" width="${String(oiShortW)}" height="12" fill="#ff572d" fill-opacity="0.85" />
      <text x="${String(plotX)}" y="${String(oiBarY + 30)}" fill="#00ff99" font-family="${MONO_FONT}" font-size="12" font-weight="700">Long ${escapeXml(formatCompactUsdg(data.currentLongOiAssets))} (${String(Math.round(longShare * 100))}%)</text>
      <text x="${String(plotX + plotW)}" y="${String(oiBarY + 30)}" text-anchor="end" fill="#ff572d" font-family="${MONO_FONT}" font-size="12" font-weight="700">Short ${escapeXml(formatCompactUsdg(data.currentShortOiAssets))} (${String(100 - Math.round(longShare * 100))}%)</text>
    </g>`;

    const renderPoolTvlVisual = (x, y, w) => {
      const barW = Math.max(80, w);
      const senW = Math.round(barW * senShare);
      const junW = Math.max(0, barW - senW);
      const fontSize = fitStatFontSize(poolTvlText, w + 48, 20);
      return `
        <text x="${String(x)}" y="${String(y + 16)}" fill="#fff5f9" font-family="${MONO_FONT}" font-size="${String(fontSize)}" font-weight="700">${escapeXml(poolTvlText)}</text>
        <rect x="${String(x)}" y="${String(y + 27)}" width="${String(barW)}" height="5" fill="#250917" />
        <rect x="${String(x)}" y="${String(y + 27)}" width="${String(senW)}" height="5" fill="#f2cf71" fill-opacity="0.85" />
        <rect x="${String(x + senW)}" y="${String(y + 27)}" width="${String(junW)}" height="5" fill="#ffab96" fill-opacity="0.85" />
      `;
    };

    const stats = [
      { label: 'Pool TVL (Sr / Jr)', value: poolTvlText, renderVisual: renderPoolTvlVisual },
      { label: '7d avg Vol / Pool', value: avg7dText, accent: '#ffab96' },
      { label: '7d fee yield', value: yieldText, accent: '#00ff99' },
      { label: '7d take rate', value: takeRateText },
    ];

    const subline = `24h Vol ${formatCompactUsdg(data.volume24hAssets)} · 7d Vol ${formatCompactUsdg(data.volume7dAssets)}`;
    const body = `
      ${renderPill(60, 132, 'HOUSE POOL', '#3b212d', '#ffab9666', '#fff5f9')}
      ${renderPill(60 + pillWidth('HOUSE POOL') + 12, 132, oiBadgeLabel, oiBadgeTone.bg, oiBadgeTone.border, oiBadgeTone.fg)}
      <text x="60" y="218" fill="#aa98a0" font-family="${SANS_FONT}" font-size="15" font-weight="700" letter-spacing="1.4">${heroLabel}</text>
      <text x="60" y="302" fill="#fff5f9" font-family="${MONO_FONT}" font-size="76" font-weight="700">${escapeXml(heroRatio)}</text>
      <text x="60" y="346" fill="#d8cbd0" font-family="${SANS_FONT}" font-size="16" font-weight="500">${escapeXml(subline)}</text>
      <text x="60" y="372" fill="#aa98a0" font-family="${MONO_FONT}" font-size="13">OI / Pool ${escapeXml(formatBpsPct(data.grossOiToPoolBps))} · Net skew ${escapeXml(skewLabel)}</text>
      ${visualPanelSvg}
      ${renderMetricRibbon(stats, 412)}
    `;
    return renderFrame({
      accentGlow: '#ff572d',
      eyebrow: 'LP Pool Capital Efficiency',
      footerLeftPrimary: 'Plether LP House Pool',
      footerLeftSecondary: 'Senior & Junior Vaults',
      footerAvatarAddress: null,
      footerRight: networkTag,
      bodySvg: body,
    });
  }

  if (data.kind === 'oracle_price') {
    const statusAccent =
      data.statusTone === 'positive'
        ? '#00ff99'
        : data.statusTone === 'negative'
          ? '#ff572d'
          : data.statusTone === 'warning'
            ? '#f2cf71'
            : '#ffab96';
    const change24hBps =
      data.change24hBps != null && Number.isFinite(Number(data.change24hBps))
        ? Number(data.change24hBps)
        : null;
    const has24hChange = change24hBps != null;
    const isDown24h = change24hBps != null && change24hBps < 0;
    const accent = has24hChange ? (isDown24h ? '#ff572d' : '#00ff99') : statusAccent;
    const marketLabel = String(data.market || 'PLXY');
    const regimeLabel = String(data.regime || 'Live');
    const statusPillLabel = regimeLabel.toUpperCase();
    const marketPillW = pillWidth(marketLabel);
    const statusPillX = 60 + marketPillW + 12;
    const statusPillW = pillWidth(statusPillLabel);
    const payloadPillSvg = data.updateId
      ? renderPill(statusPillX + statusPillW + 12, 134, `UPDATE #${String(data.updateId)}`, '#3b212d', '#ffab9644', '#d8cbd0')
      : '';

    const formattedPrice = formatPrice18(data.basketPrice);
    const change24hPillX = Math.min(480, 60 + Math.round(formattedPrice.length * 50) + 18);
    const change24hPillSvg =
      change24hBps != null ? renderOracleChangePill(change24hPillX, 270, change24hBps, accent) : '';

    const deltaBps =
      data.displayDeltaBps != null && Number.isFinite(Number(data.displayDeltaBps))
        ? Number(data.displayDeltaBps)
        : null;
    const deltaLabel =
      deltaBps != null ? `${deltaBps > 0 ? '+' : ''}${deltaBps.toFixed(1)} bps vs prev` : null;
    const deltaColor = has24hChange
      ? accent
      : deltaBps != null && deltaBps > 0
        ? '#00ff99'
        : deltaBps != null && deltaBps < 0
          ? '#ff572d'
          : '#d8cbd0';
    const subLine = deltaLabel
      ? `${deltaLabel} · 6-currency Pyth Hermes basket`
      : 'Atomic 6-currency Pyth Hermes FX basket';

    const stats = [
      {
        label: 'Oracle regime',
        value: regimeLabel,
        accent: statusAccent,
        dotColor: statusAccent,
      },
      {
        label: 'Max confidence',
        value:
          data.maxConfidenceBps != null && Number.isFinite(Number(data.maxConfidenceBps))
            ? `±${Number(data.maxConfidenceBps).toFixed(1)} bps`
            : '—',
      },
      data.admissionRateBps != null && Number.isFinite(Number(data.admissionRateBps))
        ? {
            label: '24h admission',
            value: `${(Number(data.admissionRateBps) / 100).toFixed(2)}%`,
            accent: Number(data.admissionRateBps) >= 9900 ? '#00ff99' : '#f2cf71',
          }
        : {
            label: 'Publish spread',
            value:
              data.spreadSeconds != null && Number.isFinite(Number(data.spreadSeconds))
                ? `${String(data.spreadSeconds)}s${data.vaaCount != null ? ` · ${String(data.vaaCount)} VAA` : ''}`
                : '—',
          },
      {
        label: 'Published (UTC)',
        value: formatUtcShort(data.observedAt),
      },
    ];

    const body = `
      ${renderPill(60, 134, marketLabel, '#3b212d', '#ffab9666', '#fff5f9')}
      ${renderPill(statusPillX, 134, statusPillLabel, `${statusAccent}22`, `${statusAccent}88`, statusAccent)}
      ${payloadPillSvg}
      <text x="60" y="222" fill="#aa98a0" font-family="${SANS_FONT}" font-size="16" font-weight="700" letter-spacing="1.4">${escapeXml(marketLabel.toUpperCase())} DISPLAY MARK</text>
      <text x="60" y="314" fill="${accent}" font-family="${MONO_FONT}" font-size="80" font-weight="700">${escapeXml(formattedPrice)}</text>
      ${change24hPillSvg}
      <text x="60" y="362" fill="${deltaColor}" font-family="${SANS_FONT}" font-size="18" font-weight="700">${escapeXml(subLine)}</text>
      ${renderOracle24hChart(data.priceHistory24h, data.basketPrice, data.observedAt, has24hChange ? accent : null)}
      ${renderMetricRibbon(stats, 412)}
    `;

    const eyebrow = data.updateId
      ? `Oracle Price Snapshot · #${String(data.updateId)}`
      : 'Pyth FX Basket Oracle Price';

    return renderFrame({
      accentGlow: accent,
      eyebrow,
      footerLeftPrimary: 'PletherOracle',
      footerLeftSecondary: 'Pyth Hermes FX Basket',
      footerAvatarAddress: null,
      footerRight: networkTag,
      bodySvg: body,
    });
  }

  if (data.kind === 'protocol_timelock') {
    const categoryColor = '#8B5CF6';
    const isExecuted = data.phase === 'executed';
    const isVerifiedDrift = data.phase === 'verified_drift';
    const statusColor = isExecuted || isVerifiedDrift ? '#00ff99' : '#f2cf71';
    const statusLabel = isExecuted
      ? 'TIMELOCK EXECUTED'
      : isVerifiedDrift
        ? 'LIVE OVERRIDE'
        : 'TIMELOCK QUEUED';
    const catPillW = pillWidth('PROTOCOL PARAM');
    const statusPillX = 60 + catPillW + 12;
    const statusPillW = pillWidth(statusLabel);
    const delayPillSvg = data.delayLabel
      ? renderPill(
          statusPillX + statusPillW + 12,
          134,
          String(data.delayLabel).toUpperCase(),
          '#3b212d',
          '#8B5CF666',
          '#e9d5ff',
        )
      : '';
    const oldVal = String(data.oldValue ?? '—');
    const newVal = String(data.newValue ?? '—');
    const oldFont = fitStatFontSize(oldVal, 430, 44);
    const newFont = fitStatFontSize(newVal, 470, 48);
    const rationaleText = data.rationale
      ? (wrapCardLines(data.rationale, 96, 1)[0] ?? '')
      : isExecuted
        ? 'Verified live on-chain parameter update after public timelock delay.'
        : isVerifiedDrift
          ? 'Live on-chain parameter differs from the pinned release manifest default.'
          : 'Queued behind public timelock — verify calldata and bounds on Insights.';
    const contractName = String(data.contractName || 'Protocol');
    const stats = [
      { label: 'Contract', value: contractName },
      {
        label: isVerifiedDrift ? 'Status' : 'Phase',
        value: isExecuted ? 'Live on-chain' : isVerifiedDrift ? 'Verified on-chain' : 'Queued',
        accent: statusColor,
        dotColor: statusColor,
      },
      {
        label: isExecuted ? 'Executed (UTC)' : isVerifiedDrift ? 'Verified (UTC)' : 'Earliest ETA (UTC)',
        value: formatUtcShort(data.effectiveAt),
      },
      {
        label: data.blockNumber ? (isVerifiedDrift ? 'Verified block' : 'Block') : 'Transaction',
        value: data.blockNumber
          ? `#${Number(data.blockNumber).toLocaleString('en-US')}`
          : data.txHash
            ? shortAddress(data.txHash)
            : 'On-chain',
      },
    ];
    const leftBoxLabel = isExecuted ? 'PREVIOUS VALUE' : isVerifiedDrift ? 'RELEASE DEFAULT' : 'CURRENT VALUE';
    const rightBoxLabel = isExecuted ? 'LIVE VALUE' : isVerifiedDrift ? 'LIVE ON-CHAIN' : 'PROPOSED VALUE';
    const eyebrow = isExecuted
      ? 'Protocol Update Executed'
      : isVerifiedDrift
        ? 'Verified Parameter Override'
        : 'Protocol Timelock Queued';
    const body = `
      ${renderPill(60, 134, 'PROTOCOL PARAM', '#8B5CF628', '#8B5CF6AA', '#e9d5ff')}
      ${renderPill(statusPillX, 134, statusLabel, `${statusColor}22`, `${statusColor}88`, statusColor)}
      ${delayPillSvg}
      <text x="60" y="214" fill="#aa98a0" font-family="${SANS_FONT}" font-size="16" font-weight="700" letter-spacing="1.4">${escapeXml(String(data.parameterName || 'Parameter').toUpperCase())}</text>
      <rect x="60" y="232" width="460" height="106" fill="#3b212d" fill-opacity="0.34" stroke="#ffab96" stroke-opacity="0.22" stroke-width="1.2" />
      <text x="84" y="262" fill="#aa98a0" font-family="${MONO_FONT}" font-size="12" font-weight="700" letter-spacing="1.2">${leftBoxLabel}</text>
      <text x="84" y="314" fill="#d8cbd0" font-family="${MONO_FONT}" font-size="${String(oldFont)}" font-weight="700">${escapeXml(oldVal)}</text>
      <path d="M548 285 H612 M598 271 L612 285 L598 299" fill="none" stroke="${categoryColor}" stroke-width="4" stroke-linecap="round" stroke-linejoin="round" />
      <rect x="640" y="232" width="500" height="106" fill="${statusColor}" fill-opacity="0.1" stroke="${statusColor}" stroke-opacity="0.65" stroke-width="1.5" />
      <text x="664" y="262" fill="${statusColor}" font-family="${MONO_FONT}" font-size="12" font-weight="700" letter-spacing="1.2">${rightBoxLabel}</text>
      <text x="664" y="314" fill="${statusColor}" font-family="${MONO_FONT}" font-size="${String(newFont)}" font-weight="700">${escapeXml(newVal)}</text>
      <text x="60" y="378" fill="#d8cbd0" font-family="${SANS_FONT}" font-size="18" font-weight="500">${escapeXml(rationaleText)}</text>
      ${renderMetricRibbon(stats, 412)}
    `;
    const footerRight = data.txHash ? `tx ${shortAddress(data.txHash)} · ${networkTag}` : networkTag;
    return renderFrame({
      accentGlow: categoryColor,
      eyebrow,
      footerLeftPrimary: 'Protocol Governance',
      footerLeftSecondary: contractName,
      footerAvatarAddress: null,
      footerRight,
      bodySvg: body,
      topAccentBar: categoryColor,
    });
  }

  if (data.kind === 'trading_summary') {
    const categoryColor = '#F2CF71';
    const badgeLabel = String(data.badgeLabel || 'WEEKLY TAPE').toUpperCase();
    const hasBadDebt = data.badDebtAssets != null && String(data.badDebtAssets).trim() !== '';
    const badDebtZero = hasBadDebt && String(data.badDebtAssets) === '0';
    const windowTag = data.activityWindowLabel ? String(data.activityWindowLabel).trim() : '';
    const windowSuffix = windowTag ? ` (${windowTag})` : '';
    const catPillW = pillWidth('TRADING SUMMARY');
    const badgePillX = 60 + catPillW + 12;
    const badgePillW = pillWidth(badgeLabel);
    const zeroAdlPillSvg = badDebtZero
      ? renderPill(badgePillX + badgePillW + 12, 134, '0 BAD DEBT · 0 ADL', '#00ff9920', '#00ff9988', '#00ff99')
      : '';
    const heroText =
      data.headlineValueOverride ??
      (data.headlineMetricAssets ? formatCompactUsdg(String(data.headlineMetricAssets)) : 'Unavailable');
    const heroFontSize = heroText.length <= 12 ? 66 : heroText.length <= 16 ? 54 : 42;
    const deltaBps =
      data.deltaBps != null && Number.isFinite(Number(data.deltaBps)) ? Number(data.deltaBps) : null;
    const deltaColor = deltaBps != null && deltaBps < 0 ? '#ff572d' : '#00ff99';
    const hasDeltaArrow = deltaBps != null && deltaBps !== 0;
    const deltaArrowSvg =
      deltaBps != null && deltaBps > 0
        ? `<polygon points="60,352 65,342 70,352" fill="${deltaColor}" />`
        : deltaBps != null && deltaBps < 0
          ? `<polygon points="60,342 70,342 65,352" fill="${deltaColor}" />`
          : '';
    const deltaText =
      deltaBps != null ? `${(Math.abs(deltaBps) / 100).toFixed(1)}% vs prior` : null;
    const subParts = [
      deltaText,
      data.activeTraders != null
        ? `${Number(data.activeTraders).toLocaleString('en-US')} active traders${windowSuffix}`
        : null,
    ].filter(Boolean);
    const subLine =
      wrapCardLines(
        subParts.length > 0 ? subParts.join(' · ') : 'Verified Arbitrum One perps telemetry',
        46,
        1,
      )[0] ?? '';
    const footerSub = data.observedAt
      ? `Observed ${formatUtcShort(data.observedAt)} UTC`
      : 'Execution & OI Forensics';
    const medSec =
      data.medianLatencySeconds != null && Number.isFinite(Number(data.medianLatencySeconds))
        ? Number(data.medianLatencySeconds)
        : null;
    const latencyText =
      medSec != null ? `${medSec < 10 ? medSec.toFixed(1) : String(Math.round(medSec))}s p50` : '—';
    const fillRateBps =
      data.fillRateBps != null && Number.isFinite(Number(data.fillRateBps))
        ? Number(data.fillRateBps)
        : null;
    const fourthStat = hasBadDebt
      ? {
          label: 'Bad debt / ADL',
          value: badDebtZero ? '0 USDG · 0 ADL' : formatCompactUsdg(String(data.badDebtAssets)),
          accent: badDebtZero ? '#00ff99' : '#ff572d',
          dotColor: badDebtZero ? '#00ff99' : '#ff572d',
        }
      : fillRateBps != null
        ? {
            label: `Fill rate${windowSuffix}`,
            value: `${(fillRateBps / 100).toFixed(2)}%`,
            accent: fillRateBps >= 9800 ? '#00ff99' : fillRateBps >= 9500 ? '#f2cf71' : '#ff572d',
            dotColor: fillRateBps >= 9800 ? '#00ff99' : fillRateBps >= 9500 ? '#f2cf71' : '#ff572d',
          }
        : {
            label: 'Risk engine',
            value: 'Zero ADL',
            accent: '#00ff99',
            dotColor: '#00ff99',
          };
    const stats = [
      {
        label: data.peakOiAssets ? 'Peak / Gross OI' : '24h Volume',
        value: data.peakOiAssets
          ? formatCompactUsdg(String(data.peakOiAssets))
          : data.volume24hAssets
            ? formatCompactUsdg(String(data.volume24hAssets))
            : '—',
      },
      {
        label: `Executed fills${windowSuffix}`,
        value: data.executedFills != null ? Number(data.executedFills).toLocaleString('en-US') : '—',
      },
      {
        label: `Median latency${windowSuffix}`,
        value: latencyText,
      },
      fourthStat,
    ];
    const body = `
      ${renderPill(60, 134, 'TRADING SUMMARY', '#F2CF7128', '#F2CF71AA', '#F2CF71')}
      ${renderPill(badgePillX, 134, badgeLabel, '#3b212d', '#ffab9666', '#fff5f9')}
      ${zeroAdlPillSvg}
      <text x="60" y="218" fill="#aa98a0" font-family="${SANS_FONT}" font-size="16" font-weight="700" letter-spacing="1.4">${escapeXml(String(data.periodLabel || 'VOLUME').toUpperCase())}</text>
      <text x="60" y="302" fill="${categoryColor}" font-family="${MONO_FONT}" font-size="${String(heroFontSize)}" font-weight="700">${escapeXml(heroText)}</text>
      ${deltaArrowSvg}
      <text x="${hasDeltaArrow ? '78' : '60'}" y="354" fill="${deltaBps != null ? deltaColor : '#d8cbd0'}" font-family="${SANS_FONT}" font-size="18" font-weight="700">${escapeXml(subLine)}</text>
      ${renderSummaryRightVisual(data.dailyActivitySeries, data.longOiAssets, data.shortOiAssets, categoryColor, badDebtZero)}
      ${renderMetricRibbon(stats, 412)}
    `;
    return renderFrame({
      accentGlow: categoryColor,
      eyebrow: 'Protocol Trading Summary',
      footerLeftPrimary: 'PLXY-PERP Tape',
      footerLeftSecondary: footerSub,
      footerAvatarAddress: null,
      footerRight: networkTag,
      bodySvg: body,
      topAccentBar: categoryColor,
    });
  }

  if (data.kind === 'partnership_lockup') {
    const categoryColor = '#3B82F6';
    const badgeLabel = String(data.badgeLabel || 'ECOSYSTEM').toUpperCase();
    const catPillW = pillWidth('PARTNERSHIP');
    const badgePillX = 60 + catPillW + 12;
    const partnerName = String(data.partnerName || 'Partner').trim();
    const lockupPartner = partnerName.toUpperCase();
    const lockupText = `PLETHER × ${lockupPartner}`;
    const lockupFont = lockupText.length <= 22 ? 54 : lockupText.length <= 30 ? 44 : 36;
    const headlineLines = wrapCardLines(data.headline || '', 62, 2);
    const headlineSvg = headlineLines
      .map(
        (line, idx) =>
          `<text x="60" y="${String(312 + idx * 36)}" fill="#fff5f9" font-family="${SANS_FONT}" font-size="27" font-weight="700">${escapeXml(line)}</text>`,
      )
      .join('');
    const sublineY = headlineLines.length > 1 ? 386 : 356;
    const sublineSvg = data.subline
      ? `<text x="60" y="${String(sublineY)}" fill="#d8cbd0" font-family="${SANS_FONT}" font-size="18" font-weight="500">${escapeXml(wrapCardLines(data.subline, 96, 1)[0] ?? '')}</text>`
      : '';
    const defaultMetrics = [
      { label: 'Network', value: data.networkName || 'Arbitrum One' },
      { label: 'Partner', value: partnerName, accent: '#93c5fd' },
      { label: 'Settlement', value: 'USDG' },
      { label: 'Security', value: 'Cantina Audited', accent: '#00ff99' },
    ];
    const metricsFromPills =
      Array.isArray(data.proofPills) && data.proofPills.length > 0
        ? data.proofPills.slice(0, 4).map((pill, idx) => ({
            label: idx === 0 ? 'Stack' : idx === 1 ? 'Verification' : idx === 2 ? 'Settlement' : 'Status',
            value: String(pill),
            accent: idx === 0 ? '#93c5fd' : undefined,
          }))
        : defaultMetrics;
    const stats =
      Array.isArray(data.metrics) && data.metrics.length > 0
        ? data.metrics.slice(0, 4).map((m) => ({
            label: String(m.label || ''),
            value: String(m.value || ''),
            accent: m.accent,
          }))
        : metricsFromPills;
    const body = `
      ${renderPill(60, 134, 'PARTNERSHIP', '#3B82F628', '#3B82F6AA', '#93c5fd')}
      ${renderPill(badgePillX, 134, badgeLabel, '#3b212d', '#ffab9666', '#fff5f9')}
      <text x="60" y="252" fill="#fff5f9" font-family="${SANS_FONT}" font-size="${String(lockupFont)}" font-weight="700" letter-spacing="-0.8">PLETHER <tspan fill="${categoryColor}">×</tspan> ${escapeXml(lockupPartner)}</text>
      ${headlineSvg}
      ${sublineSvg}
      ${renderMetricRibbon(stats, 412)}
    `;
    return renderFrame({
      accentGlow: categoryColor,
      eyebrow: 'Ecosystem & Partnership',
      footerLeftPrimary: `Plether × ${partnerName}`,
      footerLeftSecondary: 'Onchain Macro',
      footerAvatarAddress: null,
      footerRight: networkTag,
      bodySvg: body,
      topAccentBar: categoryColor,
    });
  }

  // Trading account overview card (distinct from Divisions card — centers life-long balance curve)
  const pnl = data.realizedPnlAssets
    ? formatSignedUsdg(data.realizedPnlAssets)
    : { text: 'Unavailable', tone: 'neutral' };
  const pnlColor = toneHex(pnl.tone);
  const chart = renderLifetimeBalanceChart(data.balancePoints, data.sparklineValues);
  const glowAccent = pnl.tone !== 'neutral' ? pnlColor : chart.accent;
  const effectiveBalance =
    data.accountBalanceAssets ??
    (data.netEquityAssets && data.netEquityAssets !== '0' ? data.netEquityAssets : null) ??
    (Array.isArray(data.balancePoints) && data.balancePoints.length > 0
      ? data.balancePoints[data.balancePoints.length - 1]?.balanceAssets
      : null) ??
    data.netEquityAssets ??
    null;
  const stats = [
    { label: 'Balance', value: effectiveBalance ? formatCompactUsdg(effectiveBalance) : 'Unavailable' },
    { label: 'Volume', value: data.volumeAssets ? formatCompactUsdg(data.volumeAssets) : 'Unavailable' },
    { label: 'Executed fills', value: data.totalTrades != null ? Number(data.totalTrades).toLocaleString('en-US') : 'Unavailable' },
    { label: 'Active days', value: data.activeDays != null ? String(data.activeDays) : 'Unavailable' },
  ];
  const accountTierPalette = resolveTierPalette(data.tier);
  const pnlFontSize = pnl.text.length <= 13 ? 46 : pnl.text.length <= 16 ? 40 : 34;
  const sinceText = formatMonthDayYear(data.firstActivityAt) ?? chart.startLabel;
  const body = `
    ${renderPill(60, 132, 'TRADING ACCOUNT', '#3b212d', '#ffab9666', '#fff5f9')}
    ${data.tier ? renderPill(264, 132, `${String(data.tier).toUpperCase()} TIER`, `${accountTierPalette.primary}22`, `${accountTierPalette.primary}88`, accountTierPalette.primary) : ''}
    <text x="60" y="216" fill="#aa98a0" font-family="${SANS_FONT}" font-size="15" font-weight="700" letter-spacing="1.4">ALL-TIME REALIZED PNL</text>
    <text x="60" y="282" fill="${pnlColor}" font-family="${MONO_FONT}" font-size="${String(pnlFontSize)}" font-weight="700">${escapeXml(pnl.text)}</text>
    <text x="60" y="330" fill="#d8cbd0" font-family="${SANS_FONT}" font-size="17" font-weight="500">${escapeXml(sinceText ? `Life-long history since ${sinceText}` : 'Life-long on-chain perps performance')}</text>
    ${chart.svg}
    ${renderMetricRibbon(stats, 412)}
  `;
  return renderFrame({
    accentGlow: glowAccent,
    eyebrow: 'Trading Account Summary',
    footerLeftPrimary: data.traderLabel,
    footerLeftSecondary: shortAddress(data.account),
    footerAvatarAddress: data.account,
    footerRight: networkTag,
    bodySvg: body,
  });
}

export function selectWalletOgCardData(summaryPayload, { tradeId = null, cardMode = null } = {}) {
  const data = summaryPayload?.data ?? summaryPayload;
  if (!data || typeof data.account !== 'string') return null;

  const account = data.account.toLowerCase();
  const handle = typeof data.identity?.discordUsername === 'string' && data.identity.discordUsername.trim()
    ? `@${data.identity.discordUsername.trim()}`
    : shortAddress(account);
  const networkName = networkLabelForChain(data.network?.chainId);
  const releaseVersion = data.network?.releaseVersion ?? null;

  if (tradeId && Array.isArray(data.activity)) {
    const closeMatch = data.activity.find(
      (row) => row && row.id === tradeId && row.activityType === 'Close' && row.pnlAssets != null,
    );
    if (closeMatch) {
      return {
        kind: 'trade',
        traderLabel: handle,
        account,
        networkName,
        releaseVersion,
        market: 'PLXY-PERP',
        side: closeMatch.side === 'long' || closeMatch.side === 'short' ? closeMatch.side : null,
        realizedPnlAssets: String(closeMatch.pnlAssets),
        price: closeMatch.price ?? null,
        sizeDelta: closeMatch.sizeDelta ?? null,
        notionalAssets: closeMatch.amountAssets ?? null,
        occurredAt: closeMatch.occurredAt ?? '',
        txHash: closeMatch.txHash ?? null,
      };
    }
    const openMatch = data.activity.find(
      (row) => row && row.id === tradeId && row.activityType === 'Open',
    );
    if (openMatch) {
      return {
        kind: 'open_trade',
        traderLabel: handle,
        account,
        networkName,
        releaseVersion,
        market: 'PLXY-PERP',
        side: openMatch.side === 'long' || openMatch.side === 'short' ? openMatch.side : null,
        price: openMatch.price ?? null,
        sizeDelta: openMatch.sizeDelta ?? null,
        notionalAssets: openMatch.amountAssets ?? null,
        occurredAt: openMatch.occurredAt ?? '',
        txHash: openMatch.txHash ?? null,
      };
    }
  }

  if (cardMode === 'position' && data.ledger?.hasPosition && data.ledger?.position) {
    const pos = data.ledger.position;
    return {
      kind: 'position',
      traderLabel: handle,
      account,
      networkName,
      releaseVersion,
      market: pos.market || 'PLXY-PERP',
      side: pos.side || 'unknown',
      size: String(pos.size ?? '0'),
      entryPrice: String(pos.entryPrice ?? '0'),
      marginAssets: String(pos.marginAssets ?? '0'),
      unrealizedPnlAssets: String(pos.unrealizedPnlAssets ?? '0'),
      liquidatable: Boolean(pos.liquidatable),
    };
  }

  const latestDiv = Array.isArray(data.divisionsHistory) ? data.divisionsHistory[0] : null;
  const seenKeys = new Set();
  const balancePoints = [];
  if (Array.isArray(data.balanceHistory)) {
    for (const pt of data.balanceHistory) {
      if (!pt || !Number.isFinite(Number(pt.timestamp)) || pt.balanceAssets == null) continue;
      const ts = Number(pt.timestamp);
      if (pt.source === 'receipt') {
        seenKeys.add(`${String(pt.blockNumber ?? '')}:${String(ts)}:${String(pt.eventType ?? '')}`);
      }
      balancePoints.push({
        timestamp: ts,
        balanceAssets: String(pt.balanceAssets),
      });
    }
  }
  if (Array.isArray(data.activity)) {
    for (const row of data.activity) {
      const receipt = row?.execution?.receipt;
      if (!receipt?.postSettlementBalanceAssets || !/^-?\d+$/.test(String(receipt.postSettlementBalanceAssets))) {
        continue;
      }
      const tsMs = Date.parse(row.occurredAt ?? '');
      if (!Number.isFinite(tsMs)) continue;
      const ts = Math.floor(tsMs / 1000);
      const key = `${String(row.blockNumber ?? '')}:${String(ts)}:${String(row.activityType ?? '')}`;
      if (seenKeys.has(key)) continue;
      seenKeys.add(key);
      const settle = BigInt(receipt.postSettlementBalanceAssets);
      const claim =
        receipt.postTraderClaimBalanceAssets && /^-?\d+$/.test(String(receipt.postTraderClaimBalanceAssets))
          ? BigInt(receipt.postTraderClaimBalanceAssets)
          : 0n;
      const total = settle + claim < 0n ? 0n : settle + claim;
      balancePoints.push({
        timestamp: ts,
        balanceAssets: total.toString(),
      });
    }
  }
  balancePoints.sort((a, b) => a.timestamp - b.timestamp);
  const sparklineValues = balancePoints
    .map((pt) => Number(pt.balanceAssets) / 1_000_000)
    .filter((n) => Number.isFinite(n));
  const latestHistoryBalance = balancePoints[balancePoints.length - 1]?.balanceAssets ?? null;
  const accountBalanceAssets =
    data.ledger?.settlementBalanceAssets ??
    (data.ledger?.netEquityAssets && data.ledger.netEquityAssets !== '0'
      ? data.ledger.netEquityAssets
      : null) ??
    latestHistoryBalance;

  return {
    kind: 'account',
    traderLabel: handle,
    account,
    networkName,
    releaseVersion,
    netEquityAssets: data.ledger?.netEquityAssets ?? null,
    accountBalanceAssets,
    realizedPnlAssets: data.performance?.realizedPnlAssets ?? null,
    volumeAssets: data.performance?.volumeAssets ?? null,
    totalTrades: data.performance?.totalTrades ?? null,
    activeDays: data.performance?.activeDays ?? null,
    firstActivityAt: data.performance?.firstActivityAt ?? null,
    tier: latestDiv?.tier ?? null,
    balancePoints,
    sparklineValues,
  };
}

function formatUtcDayMonthYear(isoOrUnix) {
  if (!isoOrUnix) return null;
  const date = typeof isoOrUnix === 'number' ? new Date(isoOrUnix * 1000) : new Date(isoOrUnix);
  if (Number.isNaN(date.getTime())) return null;
  const months = ['Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', 'Jul', 'Aug', 'Sep', 'Oct', 'Nov', 'Dec'];
  return `${String(date.getUTCDate()).padStart(2, '0')} ${months[date.getUTCMonth()]} ${String(date.getUTCFullYear())}`;
}

function formatWeekLabel(isoOrUnix) {
  const formatted = formatUtcDayMonthYear(isoOrUnix);
  return formatted ? `Week of ${formatted}` : 'Current Week';
}

function formatEndedWeekLabel(closesAt, startsAtFallback) {
  const ended = formatUtcDayMonthYear(closesAt);
  if (ended) return `Ended ${ended}`;
  return formatWeekLabel(startsAtFallback);
}

function formatReturnBps(bps) {
  if (typeof bps !== 'number' || !Number.isFinite(bps)) return null;
  const pct = bps / 100;
  return `${pct > 0 ? '+' : ''}${pct.toFixed(2)}%`;
}

function formatReturnPct(pnlRaw, equityRaw) {
  if (typeof pnlRaw !== 'string' || typeof equityRaw !== 'string') return null;
  if (!/^-?\d+$/.test(pnlRaw) || !/^\d+$/.test(equityRaw)) return null;
  const eq = BigInt(equityRaw);
  if (eq <= 0n) return null;
  const pct = (Number(BigInt(pnlRaw)) / Number(eq)) * 100;
  if (!Number.isFinite(pct)) return null;
  return `${pct > 0 ? '+' : ''}${pct.toFixed(2)}%`;
}

export function selectDivisionOgCardData(account, livePayload, publishedPayload, walletContextPayload) {
  const lower = String(account ?? '').toLowerCase();
  const live = livePayload?.data ?? livePayload;
  const pub = publishedPayload?.data ?? publishedPayload;
  const walletContext = walletContextPayload?.data ?? walletContextPayload;

  const liveStandings = Array.isArray(live?.standings) ? live.standings : [];
  const pubStandings = Array.isArray(pub?.standings) ? pub.standings : [];

  const liveEntry = liveStandings.find((s) => typeof s?.address === 'string' && s.address.toLowerCase() === lower);
  const pubEntry = pubStandings.find((s) => typeof s?.address === 'string' && s.address.toLowerCase() === lower);
  const historyWeek = Array.isArray(walletContext?.history)
    ? walletContext.history[0] ?? null
    : Array.isArray(walletContext?.divisionsHistory)
      ? walletContext.divisionsHistory[0] ?? null
      : null;

  if (!liveEntry && !pubEntry && !historyWeek) return null;

  const rawHandle =
    liveEntry?.discordUsername ||
    liveEntry?.displayName ||
    pubEntry?.displayName ||
    walletContext?.identity?.discordUsername ||
    historyWeek?.displayName ||
    null;
  const traderLabel = rawHandle && String(rawHandle).trim()
    ? (String(rawHandle).trim().startsWith('@') ? String(rawHandle).trim() : `@${String(rawHandle).trim()}`)
    : shortAddress(lower);

  const chainId =
    walletContext?.network?.chainId ??
    livePayload?.meta?.chainId ??
    publishedPayload?.meta?.chainId ??
    walletContextPayload?.meta?.chainId ??
    live?.chainId ??
    pub?.chainId ??
    null;
  const networkName = networkLabelForChain(chainId);

  // Awarded tier comes ONLY from published standings (never live provisional week).
  const awardedTier = pubEntry?.tier ?? historyWeek?.tier ?? null;

  if (liveEntry) {
    const bridge = walletContext?.liveWeek?.equityBridge;
    const returnVal =
      formatReturnBps(liveEntry.weeklyReturnBps) ??
      (typeof liveEntry.weeklyReturn === 'number' && Number.isFinite(liveEntry.weeklyReturn)
        ? `${liveEntry.weeklyReturn > 0 ? '+' : ''}${(liveEntry.weeklyReturn * 100).toFixed(2)}%`
        : null) ??
      formatReturnPct(liveEntry.weeklyPnlAssets, liveEntry.adjustedEquityAssets) ??
      formatReturnPct(bridge?.weeklyPnlAssets, bridge?.adjustedEquityAssets) ??
      '—';
    return {
      kind: 'division',
      traderLabel,
      account: lower,
      networkName,
      tier: awardedTier,
      rank: typeof liveEntry.rank === 'number' ? liveEntry.rank : null,
      weeklyReturnLabel: returnVal,
      weeklyPnlAssets: liveEntry.weeklyPnlAssets ?? null,
      activeDays: typeof liveEntry.activeDays === 'number' ? liveEntry.activeDays : 0,
      movement: null,
      weekLabel: formatWeekLabel(
        live?.weekStartsAt ??
          live?.week?.startsAt ??
          live?.weekStart ??
          walletContext?.liveWeek?.weekStartsAt,
      ),
      provisional: true,
    };
  }

  const ref = pubEntry ?? historyWeek;
  const returnVal =
    (typeof ref.weeklyReturn === 'number' && Number.isFinite(ref.weeklyReturn)
      ? `${ref.weeklyReturn > 0 ? '+' : ''}${(ref.weeklyReturn * 100).toFixed(2)}%`
      : null) ??
    formatReturnBps(ref.weeklyReturnBps) ??
    formatReturnPct(ref.weeklyPnlAssets, ref.adjustedEquityAssets) ??
    '—';

  return {
    kind: 'division',
    traderLabel,
    account: lower,
    networkName,
    tier: awardedTier,
    rank: typeof ref.rank === 'number' ? ref.rank : null,
    weeklyReturnLabel: returnVal,
    weeklyPnlAssets: ref.weeklyPnlAssets ?? null,
    activeDays: typeof ref.activeDays === 'number' ? ref.activeDays : 0,
    movement: ref.movement ?? null,
    weekLabel: formatEndedWeekLabel(
      pub?.week?.closesAt ?? historyWeek?.weekClosesAt,
      pub?.week?.startsAt ?? historyWeek?.weekStartsAt ?? historyWeek?.weekStart,
    ),
    provisional: false,
  };
}

export function selectLiquidityEfficiencyOgCardData(efficiencyPayload) {
  const data = efficiencyPayload?.data ?? efficiencyPayload;
  const summary = data?.summary;
  if (!summary || typeof summary !== 'object') return null;

  const series7d = Array.isArray(data.series7d) ? data.series7d : [];
  const series30d = Array.isArray(data.series30d) ? data.series30d : [];
  const chosenSeries = series7d.length > 0 ? series7d : series30d;
  const turnoverSeriesX100 = chosenSeries.map((b) =>
    typeof b?.annualizedTurnoverDailyX100 === 'number' ? b.annualizedTurnoverDailyX100 : null,
  );

  return {
    kind: 'liquidity_efficiency',
    networkName: networkLabelForChain(data.network?.chainId),
    releaseVersion: data.network?.releaseVersion ?? null,
    poolTvlAssets: summary.poolTvlAssets ?? null,
    seniorTvlAssets: summary.seniorTvlAssets ?? null,
    juniorTvlAssets: summary.juniorTvlAssets ?? null,
    volume24hAssets: String(summary.volume24hAssets ?? '0'),
    volume7dAssets: String(summary.volume7dAssets ?? '0'),
    turnover24hX100: summary.turnover24hX100 ?? null,
    turnover7dAvgDailyX100: summary.turnover7dAvgDailyX100 ?? null,
    turnover30dAvgDailyX100: summary.turnover30dAvgDailyX100 ?? null,
    effectiveTakeRate7dBpsX100: summary.effectiveTakeRate7dBpsX100 ?? null,
    annualizedFeeYield7dBps: summary.annualizedFeeYield7dBps ?? null,
    currentLongOiAssets: String(summary.currentLongOiAssets ?? '0'),
    currentShortOiAssets: String(summary.currentShortOiAssets ?? '0'),
    currentGrossOiAssets: String(summary.currentGrossOiAssets ?? '0'),
    currentNetSkewAssets: String(summary.currentNetSkewAssets ?? '0'),
    grossOiToPoolBps: summary.grossOiToPoolBps ?? null,
    netSkewToPoolBps: summary.netSkewToPoolBps ?? null,
    turnoverSeriesX100,
    observedAt: data.observedAt ?? null,
  };
}

function formatLeverageX100(levX100) {
  if (levX100 == null || !Number.isFinite(Number(levX100)) || Number(levX100) <= 0) return '—';
  const val = Number(levX100) / 100;
  return val >= 100 ? `${val.toFixed(0)}×` : `${val.toFixed(val < 10 ? 2 : 1)}×`;
}

function formatDurationCompact(seconds) {
  if (seconds == null || !Number.isFinite(Number(seconds)) || Number(seconds) < 0) return '—';
  const total = Math.floor(Number(seconds));
  if (total < 60) return `${String(total)}s`;
  const days = Math.floor(total / 86_400);
  const hours = Math.floor((total % 86_400) / 3_600);
  const mins = Math.floor((total % 3_600) / 60);
  if (days > 0) return hours > 0 ? `${String(days)}d ${String(hours)}h` : `${String(days)}d`;
  if (hours > 0) return mins > 0 ? `${String(hours)}h ${String(mins)}m` : `${String(hours)}h`;
  return `${String(mins)}m`;
}

export function selectPositionLifecycleOgCardData(detailPayload) {
  const data = detailPayload?.data ?? detailPayload;
  const pos = data?.position;
  if (!data || typeof data.account !== 'string' || !pos || typeof pos !== 'object') return null;

  const account = data.account.toLowerCase();
  const rawHandle = data.identity?.discordUsername;
  const traderLabel =
    typeof rawHandle === 'string' && rawHandle.trim()
      ? `@${rawHandle.trim().replace(/^@/, '')}`
      : shortAddress(account);
  const chainId = data.network?.chainId ?? detailPayload?.meta?.chainId ?? null;
  const networkName = networkLabelForChain(chainId);
  const releaseVersion = data.network?.releaseVersion ?? null;
  const status = pos.status === 'closed' || pos.status === 'liquidated' ? pos.status : 'open';
  const liqBps =
    status === 'open'
      ? (pos.currentLiquidationBps ?? pos.closestLiquidationBps)
      : pos.closestLiquidationBps;
  const liqBufferLabel =
    status === 'liquidated'
      ? '0.00% (Liq)'
      : liqBps != null && Number.isFinite(Number(liqBps))
        ? `${(Number(liqBps) / 100).toFixed(2)}%`
        : '—';

  return {
    kind: 'position_lifecycle',
    traderLabel,
    account,
    networkName,
    releaseVersion,
    market: pos.market || 'PLXY-PERP',
    side: pos.side === 'long' || pos.side === 'short' ? pos.side : 'unknown',
    status,
    positionId: String(pos.positionId || ''),
    netPnlAssets: String(pos.netPnlAssets ?? '0'),
    roiBps: pos.roiBps != null && Number.isFinite(Number(pos.roiBps)) ? Number(pos.roiBps) : null,
    entryPrice: String(pos.entryPrice ?? '0'),
    exitOrMarkPrice: pos.exitPrice ?? data.currentMarkPrice ?? null,
    peakNotionalAssets: String(pos.peakNotionalAssets ?? '0'),
    maxLeverageLabel: formatLeverageX100(pos.maxLeverageX100),
    mfePnlAssets: String(pos.mfePnlAssets ?? '0'),
    maePnlAssets: String(pos.maePnlAssets ?? '0'),
    liqBufferLabel,
    durationLabel: formatDurationCompact(pos.durationSeconds),
  };
}

function extractEventLogIndex(ev) {
  if (ev?.logIndex != null && /^\d+$/.test(String(ev.logIndex))) {
    return String(ev.logIndex);
  }
  if (typeof ev?.id === 'string') {
    const idx = ev.id.lastIndexOf(':');
    if (idx >= 0) {
      const suffix = ev.id.slice(idx + 1);
      if (/^\d+$/.test(suffix)) return suffix;
    }
  }
  return null;
}

export function selectTxOgCardData(txPayload, { logIndex = null } = {}) {
  const data = txPayload?.data ?? txPayload;
  const events = Array.isArray(data?.events) ? data.events : [];
  if (events.length === 0) return null;

  let selectedEvent = null;
  if (logIndex != null && /^\d+$/.test(String(logIndex))) {
    selectedEvent = events.find((ev) => extractEventLogIndex(ev) === String(logIndex)) ?? null;
  }
  if (!selectedEvent) {
    selectedEvent =
      events.find((ev) => ev?.execution != null && (ev.activityType === 'Open' || ev.activityType === 'Close')) ??
      events.find((ev) => ev?.activityType === 'Open' || ev?.activityType === 'Close') ??
      events[0];
  }
  if (!selectedEvent || typeof selectedEvent.account !== 'string') return null;

  const account = selectedEvent.account.toLowerCase();
  const rawHandle = selectedEvent.discordUsername;
  const traderLabel =
    typeof rawHandle === 'string' && rawHandle.trim()
      ? `@${rawHandle.trim().replace(/^@/, '')}`
      : shortAddress(account);
  const chainId = data.network?.chainId ?? txPayload?.meta?.chainId ?? null;
  const networkName = networkLabelForChain(chainId);
  const releaseVersion = data.network?.releaseVersion ?? null;
  const side = selectedEvent.side === 'long' || selectedEvent.side === 'short' ? selectedEvent.side : null;
  const notionalAssets =
    selectedEvent.execution?.receipt?.executionNotionalAssets ?? selectedEvent.amountAssets ?? null;

  if (selectedEvent.activityType === 'Close' && selectedEvent.pnlAssets != null) {
    return {
      kind: 'trade',
      traderLabel,
      account,
      networkName,
      releaseVersion,
      market: 'PLXY-PERP',
      side,
      realizedPnlAssets: String(selectedEvent.pnlAssets),
      price: selectedEvent.price ?? null,
      sizeDelta: selectedEvent.sizeDelta ?? null,
      notionalAssets,
      occurredAt: selectedEvent.occurredAt ?? '',
      txHash: selectedEvent.txHash ?? data.txHash ?? null,
    };
  }

  if (selectedEvent.activityType === 'Open') {
    return {
      kind: 'open_trade',
      traderLabel,
      account,
      networkName,
      releaseVersion,
      market: 'PLXY-PERP',
      side,
      price: selectedEvent.price ?? null,
      sizeDelta: selectedEvent.sizeDelta ?? null,
      notionalAssets,
      occurredAt: selectedEvent.occurredAt ?? '',
      txHash: selectedEvent.txHash ?? data.txHash ?? null,
    };
  }

  return null;
}

function mapOracleComponents(components) {
  if (!Array.isArray(components)) return [];
  return components.map((comp) => ({
    symbol: String(comp?.symbol ?? ''),
    feedSymbol: comp?.feedSymbol ?? null,
    price: comp?.price ?? null,
    rawPrice: comp?.rawPrice ?? null,
    exponent: comp?.exponent != null ? Number(comp.exponent) : null,
    weightBps: comp?.weightBps != null ? Number(comp.weightBps) : null,
    confidenceBps: comp?.confidenceBps != null ? Number(comp.confidenceBps) : null,
    healthy: !comp?.confidenceExceeded,
  }));
}

function mapOraclePriceHistory24h(points) {
  if (!Array.isArray(points)) return [];
  return points
    .filter((pt) => pt?.timestamp != null && pt?.basketPrice != null)
    .map((pt) => ({
      timestamp: pt.timestamp,
      basketPrice: String(pt.basketPrice),
    }));
}

export function selectOracleHealthOgCardData(healthPayload) {
  const data = healthPayload?.data ?? healthPayload;
  if (!data?.live?.basketPrice) return null;

  const components = mapOracleComponents(data.components);
  const maxObservedConfidenceBps = components.reduce((acc, comp) => {
    if (comp.confidenceBps != null && Number.isFinite(comp.confidenceBps)) {
      return acc == null ? comp.confidenceBps : Math.max(acc, comp.confidenceBps);
    }
    return acc;
  }, null);
  const regime = String(data.regime || 'Live');
  const statusTone = regime === 'Live' ? 'positive' : regime === 'Frozen' ? 'negative' : 'warning';
  const chainId = data.network?.chainId ?? healthPayload?.meta?.chainId ?? null;

  return {
    kind: 'oracle_price',
    networkName: networkLabelForChain(chainId),
    releaseVersion: data.network?.releaseVersion ?? null,
    market: 'PLXY',
    basketPrice: String(data.live.basketPrice),
    updateId: data.live.latestUpdateId ?? null,
    regime,
    statusTone,
    change24hBps: data.live.displayChange24hBps ?? null,
    maxConfidenceBps: maxObservedConfidenceBps ?? data.live.maxComponentConfidenceBps ?? null,
    spreadSeconds: data.live.spreadSeconds ?? null,
    admissionRateBps: data.summary24h?.admissionRateBps ?? null,
    observedAt: data.live.latestPublishTime ?? data.observedAt ?? '',
    priceHistory24h: mapOraclePriceHistory24h(data.priceHistory24h),
    components,
  };
}

export function selectMacroHubOgCardData(manifest, origin = 'https://insights.plether.com') {
  if (!manifest) return null;
  const nextEv = Array.isArray(manifest.events)
    ? [...manifest.events]
        .filter((e) => e.schedulingStatus === 'scheduled' && e.effectiveAt)
        .sort((a, b) => Date.parse(a.effectiveAt) - Date.parse(b.effectiveAt))[0] ?? null
    : null;
  const networkName = manifest.network === 'sepolia' ? 'Arbitrum Sepolia' : 'Arbitrum One';
  return {
    kind: 'macro_schedule',
    title: 'Plether Macro — USD Event Lab',
    subtitle: 'Measured PLXY price paths & surprise reactions for US NFP and US CPI',
    effectiveAt: nextEv?.effectiveAt ?? null,
    evidenceLabel: 'Public read-only telemetry · Pyth FX basket (PLXY)',
    canonicalUrl: `${origin}/macro`,
    networkName,
  };
}

export function selectMacroSeriesOgCardData(manifest, catalystKey, origin = 'https://insights.plether.com') {
  const cat = Array.isArray(manifest?.catalysts)
    ? manifest.catalysts.find((c) => c.key === catalystKey)
    : null;
  if (!cat) return null;
  const nextEv = Array.isArray(manifest.events)
    ? [...manifest.events]
        .filter((e) => e.catalyst === catalystKey && e.schedulingStatus === 'scheduled' && e.effectiveAt)
        .sort((a, b) => Date.parse(a.effectiveAt) - Date.parse(b.effectiveAt))[0] ?? null
    : null;
  const networkName = manifest.network === 'sepolia' ? 'Arbitrum Sepolia' : 'Arbitrum One';
  return {
    kind: 'macro_schedule',
    title: cat.title,
    subtitle: cat.seriesDefinition,
    effectiveAt: nextEv?.effectiveAt ?? null,
    evidenceLabel: `${cat.reporter} · ${cat.reportingUnit}`,
    canonicalUrl: `${origin}/macro/${cat.key}`,
    networkName,
  };
}

export function selectMacroEventOgCardData(eventSnapshot, origin = 'https://insights.plether.com', cardId) {
  if (!eventSnapshot?.event || !eventSnapshot?.catalyst) return null;
  const { event, catalyst, archivedMetrics, cohort } = eventSnapshot;
  const networkName = eventSnapshot.network === 'sepolia' ? 'Arbitrum Sepolia' : 'Arbitrum One';
  // Cached link previews are pinned to the publication. Never fetch live prices
  // or take a number supplied by the requester.
  if (Array.isArray(eventSnapshot.peers) && Array.isArray(cohort?.scenarios) && event.values) {
    const vm = buildMacroEventViewModel({ snapshot: eventSnapshot, nowMs: Date.parse(eventSnapshot.asOf) });
    const options = macroShareOptions(vm, eventSnapshot, networkName, origin, cardId);
    const selected = options.find(card => card.id === cardId) ?? options[0];
    if (selected) return selected.data;
  }
  const details = {
    slug: event.slug,
    catalystKey: catalyst.key,
    catalystTitle: catalyst.title,
    referencePeriodLabel: event.referencePeriod,
    effectiveAt: event.effectiveAt,
    schedulingStatus: event.schedulingStatus,
    contentRevision: event.contentRevision,
    networkName,
    canonicalUrl: `${origin}/macro/${event.slug}`,
  };
  // Older publishers sent a minimal snapshot with no comparison set.
  for (const horizon of ['90m', '60m', '15m']) {
    const checkpoint = archivedMetrics?.[`return${horizon}`];
    if (checkpoint?.complete && Number.isFinite(checkpoint.returnPct)) {
      return {
        ...details,
        kind: 'macro_recap',
        horizon,
        priceOnly: event.values?.firstActual == null,
        returnPct: checkpoint.returnPct,
      };
    }
  }

  return {
    ...details,
    kind: 'macro_matrix',
    medianAbs15mPct: cohort?.medianAbs15mPct,
    eligiblePriceCount: cohort?.eligiblePriceCount,
    sessionWindow: event.sessionWindow,
  };
}

export function selectOracleUpdateOgCardData(updatePayload) {
  const data = updatePayload?.data ?? updatePayload;
  const upd = data?.update;
  if (!upd?.basketPrice) return null;

  const regime =
    upd.status === 'admitted'
      ? 'Admitted'
      : upd.status === 'warning'
        ? 'Spread warning'
        : upd.status === 'degraded'
          ? 'Guard alert'
          : 'Unknown';
  const statusTone =
    upd.status === 'admitted' ? 'positive' : upd.status === 'degraded' ? 'negative' : 'warning';
  const chainId = data.network?.chainId ?? updatePayload?.meta?.chainId ?? null;

  return {
    kind: 'oracle_price',
    networkName: networkLabelForChain(chainId),
    releaseVersion: data.network?.releaseVersion ?? null,
    market: 'PLXY',
    basketPrice: String(upd.basketPrice),
    updateId: upd.id != null ? String(upd.id) : null,
    regime,
    statusTone,
    displayDeltaBps: upd.displayDeltaBps ?? null,
    change24hBps: upd.displayChange24hBps ?? null,
    maxConfidenceBps: upd.maxComponentConfidenceBps ?? null,
    spreadSeconds: upd.spreadSeconds ?? null,
    vaaCount: upd.vaaCount ?? null,
    observedAt: upd.maxPublishTime ?? '',
    priceHistory24h: mapOraclePriceHistory24h(data.priceHistory24h),
    components: mapOracleComponents(data.components),
  };
}

export function selectTradingSummaryOgCardData(qualityPayload, efficiencyPayload = null) {
  const quality = qualityPayload?.data ?? qualityPayload;
  const eff = efficiencyPayload?.data ?? efficiencyPayload;
  const effSummary = eff?.summary ?? null;
  if (!quality && !effSummary) return null;

  const chainId = quality?.network?.chainId ?? eff?.network?.chainId ?? null;
  const releaseVersion = quality?.network?.releaseVersion ?? eff?.network?.releaseVersion ?? null;
  const cohort24h = Array.isArray(quality?.orderReliability)
    ? quality.orderReliability.find((row) => row?.windowSeconds === 86400) ?? quality.orderReliability[0]
    : null;
  const vol7d = effSummary?.volume7dAssets && String(effSummary.volume7dAssets) !== '0'
    ? String(effSummary.volume7dAssets)
    : null;
  const vol24h = quality?.volume24hAssets ?? effSummary?.volume24hAssets ?? null;
  const timelineBuckets = Array.isArray(cohort24h?.timeline)
    ? cohort24h.timeline.map((b) => (typeof b?.executedOrders === 'number' ? b.executedOrders : 0))
    : Array.isArray(eff?.series7d)
      ? eff.series7d.map((b) => (typeof b?.annualizedTurnoverDailyX100 === 'number' ? b.annualizedTurnoverDailyX100 : 0))
      : [];

  return {
    kind: 'trading_summary',
    networkName: networkLabelForChain(chainId),
    releaseVersion,
    badgeLabel: vol7d ? '7D TAPE' : '24H TAPE',
    periodLabel: vol7d ? '7D NOTIONAL VOLUME' : '24H NOTIONAL VOLUME',
    activityWindowLabel: vol7d ? '24h' : null,
    headlineMetricAssets: vol7d ?? (vol24h != null ? String(vol24h) : null),
    volume24hAssets: vol24h != null ? String(vol24h) : null,
    peakOiAssets: effSummary?.currentGrossOiAssets ? String(effSummary.currentGrossOiAssets) : null,
    longOiAssets: effSummary?.currentLongOiAssets ? String(effSummary.currentLongOiAssets) : null,
    shortOiAssets: effSummary?.currentShortOiAssets ? String(effSummary.currentShortOiAssets) : null,
    executedFills: typeof cohort24h?.executedOrders === 'number' ? cohort24h.executedOrders : null,
    fillRateBps: typeof cohort24h?.fillRateBps === 'number' ? cohort24h.fillRateBps : null,
    medianLatencySeconds:
      typeof quality?.executionLatency?.seconds?.p50 === 'number'
        ? quality.executionLatency.seconds.p50
        : null,
    activeTraders: typeof cohort24h?.activeAccounts === 'number' ? cohort24h.activeAccounts : null,
    badDebtAssets: null,
    dailyActivitySeries: timelineBuckets,
    observedAt: quality?.observedAt ?? eff?.observedAt ?? null,
  };
}
