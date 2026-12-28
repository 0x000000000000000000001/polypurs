# Node.js + Yarn + npm monorepo build
FROM node:20.14-bookworm-slim AS deps
WORKDIR /monorepo

COPY package.json yarn.lock /monorepo/
RUN yarn install --frozen-lockfile
RUN npm install --prefix /monorepo/tools typescript eslint
RUN npm install --global pnpm@9.4.0 @types/node@20.14.2

FROM deps AS build
WORKDIR /monorepo
COPY packages/ /monorepo/packages/
RUN yarn build

FROM node:20.14-bookworm-slim AS runner
WORKDIR /app
ENV NODE_ENV=production

COPY --from=build /monorepo/packages/web/dist /app/dist
COPY --from=deps /monorepo/node_modules /app/node_modules

RUN yarn install --production && yarn cache clean
RUN yarn cache clean && yarn install --production

USER 10001
EXPOSE 3000
CMD ["node", "/app/dist/server.js"]
