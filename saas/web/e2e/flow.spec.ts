import { test, expect, type Page } from "@playwright/test";
import fs from "node:fs";
import path from "node:path";
import { execFileSync } from "node:child_process";
import AxeBuilder from "@axe-core/playwright";

const root = path.resolve(import.meta.dirname, "../..");
const fixture = path.join(root, ".data", "browser-fixture.zip");
test.beforeAll(() => {
  fs.mkdirSync(path.dirname(fixture), { recursive: true });
  execFileSync("python3", [
    "-c",
    `import zipfile,sys\nwith zipfile.ZipFile(sys.argv[1],"w") as z:\n z.writestr("WhatsApp Chat.txt", "01/09/2026, 09:00 - Alice: Podemos revisar nossa proposta?\\n01/09/2026, 09:05 - Bruno: Sim, quero combinar os próximos passos.\\n02/09/2026, 10:00 - Alice: Combinamos amanhã às dez.\\n02/09/2026, 10:05 - Bruno: Perfeito, obrigado pela atenção.")`,
    fixture,
  ]);
});

async function register(page: Page, email: string, password: string) {
  await page.goto("/register");
  const capabilities = await page.request.get("/api/v1/capabilities");
  // Anonymous access is denied; the visible environment banner is checked after signup.
  expect(capabilities.status()).toBe(403);
  await page.getByLabel("Seu nome", { exact: true }).fill("Marina Teste");
  await page.getByLabel("E-mail", { exact: true }).fill(email);
  await page.getByLabel("Senha", { exact: true }).fill(password);
  await page.getByRole("button", { name: "Criar minha conta" }).click();
  await expect(
    page.getByRole("heading", { name: "Olá, Marina." }),
  ).toBeVisible();
  await expect(
    page.getByText(/Ambiente de testes · As respostas de IA são sintéticas/),
  ).toBeVisible();
}

const checkAccessibility = async (page: Page, context: string) => {
  const { violations } = await new AxeBuilder({ page })
    .withTags(["wcag2a", "wcag2aa", "wcag21a", "wcag21aa"])
    .analyze();
  expect(
    violations.map((v) => ({
      id: v.id,
      nodes: v.nodes.map((n) => ({
        target: n.target,
        summary: n.failureSummary,
      })),
    })),
    context,
  ).toEqual([]);
};

async function scrollbar(page: Page, selector: string) {
  // Chromium resolves the thumb's :hover color when its host is hovered.
  await page.mouse.move(-1, -1);
  return page.locator(selector).evaluate((element) => {
    const bar = getComputedStyle(element, "::-webkit-scrollbar");
    return {
      width: bar.width,
      height: bar.height,
      thumb: getComputedStyle(element, "::-webkit-scrollbar-thumb").color,
      length: bar.getPropertyValue("--scrollbar-length").trim(),
      track: getComputedStyle(element, "::-webkit-scrollbar-track")
        .backgroundColor,
    };
  });
}

async function checkMediaOptions(page: Page) {
  const caps = "**/api/v1/capabilities";
  await page.route(caps, async (route) => {
    const response = await route.fetch();
    const data = await response.json();
    data.models.push(
      {
        id: "blocked",
        name: "Voz indisponível",
        service: "gemini",
        kind: "audio",
        available: false,
        reason: "Sem credencial",
      },
      {
        id: "voice",
        name: "Áudio alternativo",
        model: "gemini-transcribe-1",
        service: "gemini",
        kind: "audio",
        available: true,
      },
      {
        id: "vision",
        name: "Imagem alternativa",
        model: "google/gemini-3.5-flash",
        service: "openrouter",
        kind: "image",
        available: true,
      },
    );
    await route.fulfill({ response, json: data });
  });
  await page.reload();
  await page.getByRole("button", { name: "Preparar mídias" }).click();
  const dialog = page.getByRole("dialog", {
    name: "Prepare o contexto da conversa",
  });
  const audio = dialog.getByRole("combobox", { name: "Modelo de transcrição" });
  const image = dialog.getByRole("combobox", { name: "Modelo de imagem" });
  const force = dialog.getByRole("checkbox", {
    name: "Reprocessar mídias já concluídas",
  });
  await expect(force).not.toBeChecked();
  await expect(force).toHaveAccessibleDescription(/cobrança adicional/);
  await expect(dialog.getByRole("checkbox")).toHaveCount(4);
  await expect(audio).toHaveValue("Áudio de teste");
  await audio.click();
  await expect(
    dialog.getByRole("option", { name: /Sem credencial/ }),
  ).toBeDisabled();
  await audio.press("ArrowDown");
  await audio.press("Enter");
  await expect(audio).toHaveValue("Áudio alternativo");
  await audio.fill("audio alt");
  await expect(dialog.getByRole("option")).toHaveCount(1);
  await audio.press("Escape");
  await expect(dialog).toBeVisible();
  await expect(audio).toHaveValue("Áudio alternativo");
  await image.fill("openrouter");
  await dialog.getByRole("option", { name: /Imagem alternativa/ }).click();
  await expect(image).toHaveValue("Imagem alternativa");
  await force.check();
  await dialog.getByRole("checkbox", { name: "Transcrever áudios" }).uncheck();
  await dialog.getByRole("checkbox", { name: "Descrever imagens" }).uncheck();
  await expect(force).toBeDisabled();
  await expect(force).not.toBeChecked();
  await dialog.getByText("Transcrever áudios").click();
  await dialog.getByText("Descrever imagens").click();
  await dialog.getByText("Reprocessar mídias já concluídas").click();
  await expect(force).toBeChecked();
  await expect(audio).toHaveValue("Áudio alternativo");
  await expect(image).toHaveValue("Imagem alternativa");
  await expect(dialog).toBeVisible();
  expect(
    await dialog.evaluate((el) => el.scrollWidth - el.clientWidth),
  ).toBeLessThanOrEqual(1);
  await checkAccessibility(page, "preparo de mídias");
  const url = "**/api/v1/processing-quotes";
  await page.route(
    url,
    (route) =>
      route.fulfill({
        json: {
          id: "review",
          max_credits: 1,
          units: 1,
          notice: "Estimativa de teste",
          steps: [],
        },
      }),
    { times: 1 },
  );
  const request = page.waitForRequest(url);
  await dialog.getByRole("button", { name: "Revisar consumo" }).click();
  expect((await request).postDataJSON()).toMatchObject({
    actions: ["audio", "image"],
    force: true,
    audio_profile_id: "voice",
    image_profile_id: "vision",
  });
  await dialog.getByRole("button", { name: "Ajustar seleção" }).click();
  await expect(force).toBeChecked();
  await dialog.getByRole("button", { name: "Fechar" }).click();
  await page.unroute(caps);
}

test("cadastro, importação real, análise, evidências e consumo", async ({
  page,
}, testInfo) => {
  const errors: string[] = [];
  page.on("pageerror", (error) => errors.push(error.message));
  test.setTimeout(180000);
  const email = `browser-${testInfo.project.name}-${Date.now()}@example.test`;
  await register(page, email, "Conversas com contexto 2026!");
  const mailDir = path.join(root, ".data", "mail");
  const message = fs
    .readdirSync(mailDir)
    .map((f) => fs.readFileSync(path.join(mailDir, f), "utf8"))
    .find((text) => text.includes(email))!;
  const token = message.match(/token=([A-Za-z0-9_-]+)/)![1];
  await page.goto(`/verify-email?token=${token}`);
  await page.getByRole("button", { name: "Confirmar meu e-mail" }).click();
  await expect(
    page.getByText("E-mail confirmado. Você já pode importar suas conversas."),
  ).toBeVisible();
  await page.getByRole("link", { name: "Continuar", exact: true }).click();
  await page
    .getByRole("button", { name: "Importar conversa", exact: true })
    .click();
  await page.getByLabel("Escolher arquivos ZIP").setInputFiles(fixture);
  await page.getByRole("button", { name: "Enviar e revisar" }).click();
  await expect(
    page.getByRole("button", { name: "Iniciar importação" }),
  ).toBeEnabled();
  await page.getByRole("button", { name: "Iniciar importação" }).click();
  await expect(
    page.getByRole("heading", { name: "Atividades", exact: true }),
  ).toBeVisible();
  await expect(
    page.getByText("Concluído", { exact: true }).first(),
  ).toBeVisible({ timeout: 45000 });
  await page.getByRole("link", { name: "Abrir conversa" }).first().click();
  await expect(
    page.getByText("Podemos revisar nossa proposta?", { exact: true }),
  ).toBeVisible();
  await checkMediaOptions(page);
  await page.getByRole("button", { name: "Nova análise" }).click();
  await page.getByRole("button", { name: "Revisar consumo" }).click();
  await expect(
    page.getByRole("button", { name: "Confirmar e iniciar" }),
  ).toBeEnabled();
  await page.getByRole("button", { name: "Confirmar e iniciar" }).click();
  await page
    .getByRole("link", { name: "Abrir análise" })
    .first()
    .waitFor({ timeout: 45000 });
  await page.getByRole("link", { name: "Abrir análise" }).first().click();
  await expect(
    page.getByText("Esta é uma resposta sintética para validar a aplicação.", {
      exact: false,
    }),
  ).toBeVisible();
  await page.getByRole("button", { name: "1", exact: true }).click();
  await expect(
    page.getByRole("dialog", { name: "Evidência · Mensagem #1" }),
  ).toBeVisible();
  await expect(
    page.getByText("Podemos revisar nossa proposta?", { exact: true }),
  ).toBeVisible();
  await page.getByRole("button", { name: "Fechar", exact: true }).click();
  await checkAccessibility(page, "resultado da análise");
  await page.goto("/billing");
  await expect(
    page.getByRole("heading", { name: "Consumo e plano" }),
  ).toBeVisible();
  await expect(
    page.getByText(/Conclusão · 1 créditos utilizados/),
  ).toBeVisible();
  await page.goto("/contacts");
  await expect(
    page.getByRole("heading", { name: "Contatos", exact: true }),
  ).toBeVisible();
  await page
    .getByRole("button", { name: "Adicionar contato", exact: true })
    .click();
  await page
    .getByRole("dialog")
    .getByLabel("Nome", { exact: true })
    .fill("Cliente Aurora");
  await page
    .getByRole("dialog")
    .getByLabel("Contexto", { exact: true })
    .selectOption("client");
  await page
    .getByLabel("Notas (opcional)")
    .fill("Contato sintético para testar organização.");
  await page
    .getByRole("button", { name: "Salvar contato", exact: true })
    .click();
  await expect(page.getByText("Cliente Aurora", { exact: true })).toBeVisible();
  await page.goto("/prompts");
  await page.getByRole("button", { name: "Criar prompt", exact: true }).click();
  await page.getByLabel("Nome do prompt").fill("Acordos em aberto");
  await page
    .getByLabel("O que você quer que a IA observe?")
    .fill("Liste acordos ainda não confirmados e cite as mensagens.");
  await page
    .getByRole("dialog")
    .getByRole("button", { name: "Criar prompt", exact: true })
    .click();
  const card = page.locator(".prompt-card").filter({
    has: page.getByRole("heading", {
      name: "Acordos em aberto",
      exact: true,
    }),
  });
  await card.getByRole("button", { name: "Abrir prompt" }).click();
  await page
    .getByLabel("O que você quer que a IA observe?")
    .fill(
      "Liste acordos em aberto, exemplos contrários e próximos passos. Cite as mensagens.",
    );
  await page.getByRole("button", { name: "Salvar nova versão" }).click();
  await expect(card.getByText("Versão 2", { exact: true })).toBeVisible();
  await page.goto("/conversations");
  await page
    .getByRole("link")
    .filter({ hasText: "browser-fixture" })
    .first()
    .click();
  await page
    .getByRole("button", { name: "Editar conversa", exact: true })
    .click();
  await page.getByLabel("Nome da conversa").fill("Projeto Aurora");
  await page
    .getByRole("dialog")
    .getByLabel("Contexto", { exact: true })
    .selectOption("business");
  await page
    .getByLabel("Contato relacionado")
    .selectOption({ label: "Cliente Aurora" });
  await page
    .getByRole("button", { name: "Salvar conversa", exact: true })
    .click();
  await expect(
    page.getByRole("heading", { name: "Projeto Aurora" }),
  ).toBeVisible();
  await expect(page.getByText("Cliente Aurora", { exact: true })).toBeVisible();
  await page.getByRole("button", { name: "Nova análise" }).click();
  const analysisDialog = page.getByRole("dialog", {
    name: "Um novo olhar para esta conversa",
  });
  await expect(
    analysisDialog.getByRole("checkbox", {
      name: /Incluir contexto do contato na análise/,
    }),
  ).toBeChecked();
  await analysisDialog.getByRole("button", { name: "Revisar consumo" }).click();
  await expect(
    analysisDialog.getByText(/Contexto do contato incluído: Cliente Aurora/),
  ).toBeVisible();
  await analysisDialog
    .getByRole("button", { name: "Confirmar e iniciar" })
    .click();
  await page
    .getByRole("link", { name: "Abrir análise" })
    .first()
    .waitFor({ timeout: 45000 });
  await page.getByRole("link", { name: "Abrir análise" }).first().click();
  await expect(
    page.getByText("Contexto do contato usado", { exact: true }),
  ).toBeVisible();
  await page.getByRole("button", { name: "Ver prompt" }).click();
  await expect(
    page.getByText("Contexto do contato enviado", { exact: true }),
  ).toBeVisible();
  await expect(
    page
      .getByRole("dialog")
      .getByText("Contato sintético para testar organização."),
  ).toBeVisible();
  await page.getByRole("button", { name: "Fechar", exact: true }).click();
  await checkAccessibility(page, "análise com contexto do contato");
  await page.goto("/contacts");
  await expect(page.getByRole("link", { name: "1 conversa" })).toBeVisible();
  await expect(
    page.getByRole("link", { name: "Projeto Aurora" }),
  ).toBeVisible();
  await page.getByRole("link", { name: "1 conversa" }).click();
  await expect(page).toHaveURL(/\/conversations\?contact_id=/);
  await expect(
    page.getByRole("link").filter({ hasText: "Projeto Aurora" }).first(),
  ).toBeVisible();
  await page
    .getByRole("link")
    .filter({ hasText: "Projeto Aurora" })
    .first()
    .click();
  await page.getByRole("tab", { name: "Ao longo do tempo" }).click();
  await expect(
    page.getByRole("heading", { name: "Ritmo da conversa" }),
  ).toBeVisible();
  await page.screenshot({
    path: path.join(root, ".data", `timeline-${testInfo.project.name}.png`),
    fullPage: true,
  });
  await checkAccessibility(page, "linha do tempo");
  await page.goto("/settings");
  await page.getByRole("button", { name: "Criar outro workspace" }).click();
  await page
    .getByRole("dialog")
    .getByLabel("Nome", { exact: true })
    .fill("Separado");
  await page
    .getByRole("button", { name: "Criar workspace", exact: true })
    .click();
  if (testInfo.project.name === "mobile")
    await page.getByRole("button", { name: "Abrir menu" }).click();
  await page
    .getByLabel("Selecionar workspace")
    .selectOption({ label: "Separado" });
  await page.goto("/conversations");
  await expect(
    page.getByText("Suas conversas merecem contexto", { exact: true }),
  ).toBeVisible();
  if (testInfo.project.name === "mobile")
    await page.getByRole("button", { name: "Abrir menu" }).click();
  await page
    .getByLabel("Selecionar workspace")
    .selectOption({ label: "Meu workspace" });
  for (const route of ["/contacts", "/prompts", "/settings", "/billing"]) {
    await page.goto(route);
    await expect(page.getByRole("heading", { level: 1 })).toBeVisible();
    await checkAccessibility(page, route);
  }
  await page.goto("/");
  await expect(
    page.getByRole("heading", { name: "Olá, Marina." }),
  ).toBeVisible();
  await page.screenshot({
    path: path.join(root, ".data", `dashboard-${testInfo.project.name}.png`),
    fullPage: true,
  });
  expect(
    await page.evaluate(
      () => document.documentElement.scrollWidth <= window.innerWidth,
    ),
  ).toBeTruthy();
  const accessibility = await new AxeBuilder({ page })
    .withTags(["wcag2a", "wcag2aa", "wcag21a", "wcag21aa"])
    .analyze();
  fs.writeFileSync(
    path.join(root, ".data", `accessibility-${testInfo.project.name}.json`),
    JSON.stringify(
      accessibility.violations.map((v) => ({
        id: v.id,
        nodes: v.nodes.map((n) => ({
          target: n.target,
          summary: n.failureSummary,
        })),
      })),
      null,
      2,
    ),
  );
  expect(accessibility.violations).toEqual([]);
  expect(errors).toEqual([]);
});

test("dados e acessos da conta e login de administrador", async ({
  page,
}, testInfo) => {
  const email = `admin-${testInfo.project.name}-${Date.now()}@example.test`;
  const password = crypto.randomUUID();
  await register(page, email, password);
  await page.goto("/admin");
  await expect(
    page.getByRole("heading", {
      name: "Sua conta não tem permissão administrativa.",
    }),
  ).toBeVisible();

  // Only the operator can grant the role. The current session picks it up on refresh.
  execFileSync(
    path.join(root, "..", "run-app.sh"),
    ["admin", "--email", email],
    { stdio: "pipe" },
  );
  await page.goto("/settings");
  const appearance = page.getByRole("region", { name: "Aparência" });
  await expect(
    page.getByRole("heading", { name: "Workspace", exact: true }),
  ).toBeVisible();
  await expect(page.getByLabel("Nome do workspace")).toHaveValue(
    "Meu workspace",
  );
  await expect(page.locator(".workspace-picker label > span")).toHaveText(
    "WORKSPACE",
  );
  await expect(appearance.getByRole("radio", { name: "Claro" })).toBeChecked();
  await expect(
    appearance.getByRole("radio", { name: "Floresta" }),
  ).toBeChecked();
  const forest = await scrollbar(page, "html");
  expect(forest.width).toBe("12px");
  expect(forest.height).toBe(forest.width);
  expect(forest.length).toBe("32px");
  expect(forest.track).toBe("rgba(0, 0, 0, 0)");
  expect(forest.thumb).not.toBe(forest.track);
  expect(await scrollbar(page, ".sidebar")).toEqual(forest);
  if (testInfo.project.name === "desktop") {
    await page.getByRole("button", { name: "Expandir barra lateral" }).click();
    await expect(page.locator(".sidebar")).toHaveClass(/expanded/);
    await page.getByRole("button", { name: "Recolher barra lateral" }).click();
    await expect(page.locator(".sidebar")).toHaveClass(/collapsed/);
  }
  await page.evaluate(() => scrollTo(0, document.documentElement.scrollHeight));
  await expect
    .poll(() =>
      page
        .locator("body")
        .evaluate((body) =>
          getComputedStyle(body).getPropertyValue("--scrollbar-y"),
        ),
    )
    .toBe("100%");
  await page.evaluate(() => scrollTo(0, 0));
  await appearance.getByRole("radio", { name: "Escuro" }).check();
  await expect(page.locator("html")).toHaveAttribute("data-mode", "dark");
  await appearance.getByRole("radio", { name: "Oceano" }).check();
  await expect(page.locator("html")).toHaveAttribute("data-theme", "ocean");
  const ocean = await scrollbar(page, "html");
  await page.reload();
  await expect(appearance.getByRole("radio", { name: "Escuro" })).toBeChecked();
  await expect(appearance.getByRole("radio", { name: "Oceano" })).toBeChecked();
  await checkAccessibility(page, "configurações modo escuro");
  await appearance.getByRole("radio", { name: "Claro" }).check();
  await expect(page.locator("html")).toHaveAttribute("data-mode", "light");
  await appearance.getByRole("radio", { name: "Violeta" }).check();
  await expect(page.locator("html")).toHaveAttribute("data-theme", "violet");
  const violet = await scrollbar(page, "html");
  expect(new Set([forest.thumb, ocean.thumb, violet.thumb]).size).toBe(3);
  expect([ocean.track, violet.track]).toEqual([forest.track, forest.track]);
  await appearance.getByRole("radio", { name: "Floresta" }).check();
  const access = page.getByRole("region", { name: "Seus dados e acessos" });
  await expect(access).toBeVisible();
  await expect(
    access.getByRole("link", { name: "Exportar meus dados" }),
  ).toHaveAttribute("href", "/api/v1/me/export");
  await expect(
    access.getByRole("link", { name: "Redefinir senha" }),
  ).toHaveAttribute("href", "/forgot-password");
  const viewport = page.viewportSize()!;
  for (const width of [
    viewport.width,
    testInfo.project.name === "mobile" ? 320 : 1001,
  ]) {
    await page.setViewportSize({ ...viewport, width });
    const boxes = await access
      .locator("a, button")
      .evaluateAll((items) =>
        items.map((item) => item.getBoundingClientRect().toJSON()),
      );
    expect(boxes).toHaveLength(4);
    expect(boxes[0].right).toBeLessThan(boxes[1].left);
    expect(boxes[0].bottom).toBeLessThan(boxes[2].top);
    expect(boxes[2].right).toBeLessThan(boxes[3].left);
    expect(boxes[1].bottom).toBeLessThan(boxes[3].top);
    expect(
      await page.evaluate(() => {
        const root = document.documentElement;
        return root.scrollWidth - root.clientWidth;
      }),
    ).toBe(0);
  }
  await page.setViewportSize(viewport);
  await page.screenshot({
    path: path.join(root, ".data", `settings-${testInfo.project.name}.png`),
    fullPage: true,
  });
  const confirm = async (button: string) => {
    const modal = page.getByRole("dialog");
    await expect(modal.locator("input")).toHaveCount(1);
    await modal.getByLabel("Confirme sua senha").fill(password);
    await modal.getByRole("button", { name: button, exact: true }).click();
    await expect(modal).toHaveCount(0);
  };
  await page
    .getByRole("button", { name: "Confirmar e-mail", exact: true })
    .click();
  await confirm("Confirmar e-mail");
  await expect(
    page.getByText("E-mail confirmado", { exact: true }),
  ).toBeVisible();
  await access.getByRole("button", { name: "Encerrar outros acessos" }).click();
  await confirm("Confirmar encerramento");

  if (testInfo.project.name === "mobile")
    await page.getByRole("button", { name: "Abrir menu" }).click();
  await page.getByRole("button", { name: "Sair da conta" }).click();
  await page.getByLabel("E-mail", { exact: true }).fill(email);
  await page.getByLabel("Senha", { exact: true }).fill(password);
  await page.getByRole("button", { name: "Entrar no workspace" }).click();
  await expect(
    page.getByRole("heading", { name: "Olá, Marina." }),
  ).toBeVisible();
  await page.goto("/admin");
  await expect(
    page.getByRole("heading", { name: "Fila e resultados" }),
  ).toBeVisible();
  expect(await scrollbar(page, ".admin-tabs")).toEqual(forest);
  if (testInfo.project.name === "mobile") {
    const tabs = page.locator(".admin-tabs");
    await tabs.evaluate((el) => el.scrollTo(el.scrollWidth, 0));
    await expect
      .poll(() =>
        tabs.evaluate((el) =>
          getComputedStyle(el, "::-webkit-scrollbar-thumb").getPropertyValue(
            "--scrollbar-x",
          ),
        ),
      )
      .toBe("100%");
    await tabs.evaluate((el) => el.scrollTo(0, 0));
  }
  await page.getByRole("button", { name: "Bibliotecas", exact: true }).click();
  await expect(page.getByText("Em uso", { exact: true }).first()).toBeVisible();
  await page.screenshot({
    path: path.join(root, ".data", `admin-${testInfo.project.name}.png`),
    fullPage: true,
  });
  await checkAccessibility(page, "administração de bibliotecas");
  await page.getByRole("button", { name: "Modelos e serviços" }).click();
  await expect(page).toHaveURL(/\/admin\?tab=providers$/);
  await page.reload();
  await expect(
    page.getByRole("heading", { name: /Catálogo do Genflow/ }),
  ).toBeVisible();
  const catalogUrl = "**/api/v1/admin/providers/models?kind=catalog&service=*";
  await page.route(catalogUrl, (route) =>
    route.fulfill({
      json: {
        updated_at: null,
        manual: false,
        items: [
          {
            service: "gemini",
            id: "opaque-choice",
            type: "Decision",
            tags: ["decision"],
            operations: [],
            canonical_id: "opaque-choice",
            pending_tags: [],
            confirmed: true,
          },
          {
            service: "fal",
            id: "media/movie",
            type: "Video",
            tags: ["video.generate", "video.edit"],
            operations: ["video.generate"],
            canonical_id: "media/movie",
            pending_tags: [],
            confirmed: true,
          },
        ],
      },
    }),
  );
  await page.getByRole("button", { name: "Explorar catálogo" }).click();
  const explorer = page.getByRole("region", { name: "Todos os modelos" });
  const capability = explorer.getByRole("combobox", {
    name: "Capacidade",
    exact: true,
  });
  await capability.fill("decisao");
  await explorer.getByRole("option", { name: /Decisão/ }).click();
  await expect(
    explorer.getByText("opaque-choice", { exact: true }),
  ).toBeVisible();
  await expect(explorer.getByText("media/movie", { exact: true })).toHaveCount(
    0,
  );
  await expect(
    page.getByRole("button", { name: "Cadastrar modelo" }),
  ).not.toBeVisible();
  await explorer.getByLabel("Serviço", { exact: true }).selectOption("fal");
  await explorer.getByLabel("Buscar no catálogo").fill("edicao de video");
  await expect(
    explorer.getByText("media/movie", { exact: true }),
  ).toBeVisible();
  await expect(explorer.getByText("Genflow · Geração de vídeo")).toBeVisible();
  await expect(
    explorer.getByRole("button", { name: /Atualizar FAL/i }),
  ).toBeDisabled();
  await checkAccessibility(page, "exploração do catálogo");
  await page.getByRole("button", { name: "Voltar ao cadastro" }).click();
  await page.unroute(catalogUrl);
  await page.getByLabel("Uso", { exact: true }).selectOption("audio");
  const service = page.getByLabel("Serviço", { exact: true });
  await service.selectOption("assemblyai");
  await expect(
    page.getByRole("button", { name: "Atualizar lista", exact: true }),
  ).toBeDisabled();
  const model = page.getByRole("combobox", { name: "Modelo", exact: true });
  await expect(model).toBeEnabled();
  await model.fill("defa");
  await page.getByRole("option", { name: /default/ }).click();
  await expect(page.getByLabel("Nome no Chatlens")).toHaveValue("default");
  for (const [provider, fileModel] of [
    ["gemini", "gemini-transcribe-1"],
    ["openrouter", "google/gemini-3.5-transcribe"],
  ]) {
    await service.selectOption(provider);
    await expect(model).toBeEnabled();
    await model.fill("transcribe");
    const list = page.getByRole("listbox", { name: "Modelos" });
    await expect(list).toBeVisible();
    await expect(list.getByText(/transcribe-live/)).toHaveCount(0);
    await list.getByText(fileModel, { exact: true }).click();
    await expect(model).toHaveValue(fileModel);
    await expect(page.getByLabel("Nome no Chatlens")).toHaveValue(fileModel);
  }
  const visionUrl =
    "**/api/v1/admin/providers/models?kind=image&service=openai";
  await page.route(visionUrl, (route) =>
    route.fulfill({
      json: {
        items: [
          {
            id: "gpt-6.2-sol",
            type: "Chat",
            confirmed: true,
            tags: ["text.generate", "vision", "reasoning"],
          },
          { id: "gpt-future", type: "Chat", confirmed: false, tags: [] },
        ],
        updated_at: null,
        manual: true,
      },
    }),
  );
  await page.getByLabel("Uso", { exact: true }).selectOption("image");
  await service.selectOption("openai");
  await model.fill("raciocinio");
  const sol = page.getByRole("option", { name: /gpt-6\.2-sol/ });
  const tags = ["Texto", "Visão", "Raciocínio"];
  await expect(sol.locator(".combo-tags > span")).toHaveText(tags);
  await expect(sol.locator(".combo-tag")).toHaveCount(0);
  await expect(sol).toContainText("Visão");
  await expect(sol).not.toContainText("a confirmar");
  await sol.click();
  await expect(model).toHaveValue("gpt-6.2-sol");
  await expect(page.locator(".combo > .combo-tags > span")).toHaveText(tags);
  await model.fill("future");
  await expect(page.getByRole("option", { name: /gpt-future/ })).toContainText(
    "Visão a confirmar",
  );
  await model.press("Escape");
  await expect(model).toHaveValue("gpt-6.2-sol");
  await page.unroute(visionUrl);
  const localUrl =
    "**/api/v1/admin/providers/models?kind=image&service=llamacpp";
  await page.route(localUrl, (route) =>
    route.fulfill({
      json: {
        items: [
          {
            id: "modelo-local",
            type: "Chat",
            confirmed: true,
            tags: ["text.generate", "vision", "tools"],
          },
        ],
        manual: true,
        updated_at: null,
      },
    }),
  );
  await service.selectOption("llamacpp");
  await model.fill("ferramentas");
  const local = page.getByRole("option", { name: /modelo-local/ });
  await expect(local.locator(".combo-tags > span")).toHaveText([
    "Texto",
    "Visão",
    "Ferramentas",
  ]);
  await local.click();
  await page.unroute(localUrl);
  await page.getByLabel("Uso", { exact: true }).selectOption("analysis");
  await service.selectOption("openrouter");
  await expect(page.getByText("OPENROUTER_API_KEY")).toBeVisible();
  await expect(page.getByLabel("Nome no Chatlens")).toHaveValue("");
  await expect(
    page.getByRole("button", { name: "Cadastrar modelo" }),
  ).toBeDisabled();
  await page.getByRole("button", { name: "Reler credenciais" }).click();
  await expect(page.getByText(/Credenciais relidas às/)).toBeVisible();
  for (const width of [
    testInfo.project.name === "mobile" ? 320 : 1001,
    viewport.width,
  ]) {
    await page.setViewportSize({ ...viewport, width });
    const overflow = await page
      .locator(".providers")
      .evaluate((el) => el.scrollWidth - el.clientWidth);
    expect(overflow).toBeLessThanOrEqual(1);
  }
  await page.screenshot({
    path: path.join(root, ".data", `services-${testInfo.project.name}.png`),
    fullPage: true,
  });
  await checkAccessibility(page, "modelos e serviços");
  await page.goto("/settings");
  await access.getByRole("button", { name: "Excluir minha conta" }).click();
  await confirm("Excluir conta e meus workspaces");
  await expect(
    page.getByRole("button", { name: "Entrar no workspace" }),
  ).toBeVisible();
});

test("páginas públicas responsivas e sem erro JavaScript", async ({
  page,
}, testInfo) => {
  await page.goto("/login");
  await expect(
    page.getByRole("heading", { name: "Bom ter você por aqui." }),
  ).toBeVisible();
  await page.screenshot({
    path: path.join(root, ".data", `login-${testInfo.project.name}.png`),
    fullPage: true,
  });
  expect(
    await page.evaluate(
      () => document.documentElement.scrollWidth <= window.innerWidth,
    ),
  ).toBeTruthy();
  await page.getByRole("link", { name: "Esqueci minha senha" }).click();
  await page.getByLabel("E-mail", { exact: true }).fill("absent@example.test");
  await page
    .getByRole("button", { name: "Enviar link de recuperação" })
    .click();
  await expect(
    page.getByText(
      "Se a conta existir, o link de recuperação chegará por e-mail.",
    ),
  ).toBeVisible();
});
